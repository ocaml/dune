open Stdune
open Dune_vcs
module Process = Dune_engine.Process
open Dune_scheduler
open Fiber.O

module Object : sig
  type t = Dune_git2.Oid.t

  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
  val compare : t -> t -> Ordering.t
  val hash : t -> int
  val to_hex : t -> string

  type resolved = t

  val of_sha1 : string -> resolved option
end = struct
  type t = Dune_git2.Oid.t

  let compare x y = Ordering.of_int (Dune_git2.Oid.compare x y)
  let to_hex = Dune_git2.Oid.to_hex
  let equal = Dune_git2.Oid.equal
  let to_dyn s = Dyn.variant "Sha1" [ Dyn.opaque s ]
  let hash = Dune_git2.Oid.hash

  type resolved = t

  let of_sha1 = Dune_git2.Oid.of_hex
end

module File = struct
  module T = struct
    type t =
      { path : Path.Local.t
      ; hash : Object.t
      }

    let compare { path; hash } t =
      let open Ordering.O in
      let= () = Path.Local.compare path t.path in
      Object.compare hash t.hash
    ;;

    let to_dyn { path; hash } =
      Dyn.record [ "path", Path.Local.to_dyn path; "hash", Object.to_dyn hash ]
    ;;
  end

  include T

  let path t = t.path
  let hash t = t.hash

  module C = Comparable.Make (T)
  module Set = C.Set
end

module Remote = struct
  type t =
    { url : string
    ; default_branch : Object.resolved option Fiber.t
    ; refs : Object.resolved String.Map.t Fiber.t
    }

  let to_dyn { url; default_branch; refs } =
    Dyn.record
      [ "url", Dyn.string url
      ; "default_branch", Dyn.opaque default_branch
      ; "refs", Dyn.opaque refs
      ]
  ;;

  let default_branch t = t.default_branch
end

type t =
  { dir : Path.t
  ; git_repo : Dune_git2.Repo.t
  ; remotes : (string, Remote.t) Table.t
  ; (* The mutex that needs to be acquired before touching [present_objects] *)
    object_mutexes : (Object.t, Fiber.Mutex.t) Table.t
  ; present_objects : (Object.t, unit) Table.t
  }

let to_dyn { dir; git_repo = _; remotes; object_mutexes; present_objects } =
  Dyn.record
    [ (* This is an external path, so we relativize to sanitize. We don't use
         [Path.to_dyn] since it wouldn't be correct and therefore confusing. *)
      "dir", Path.Expert.try_localize_external dir |> Path.to_string |> Dyn.string
    ; "remotes", Table.to_list remotes |> Dyn.list (Dyn.pair Dyn.string Remote.to_dyn)
    ; "object_mutexes", Dyn.opaque object_mutexes
    ; ( "present_objects"
      , Table.to_list present_objects |> Dyn.list (Dyn.pair Object.to_dyn Dyn.unit) )
    ]
;;

let with_mutex t obj ~f =
  let* () = Fiber.return () in
  let mutex =
    (* ideally, we'd like to clear this table if there's nobody queued for
       mutex, but it's not safe to do without tracking the number of fiber
       awaiting. *)
    Table.find_or_add t.object_mutexes obj ~f:(fun _ -> Fiber.Mutex.create ())
  in
  Fiber.Mutex.with_lock mutex ~f
;;

let lock_path dir =
  let parent = dir |> Path.parent_exn in
  Path.relative parent "rev-store.lock"
;;

let rec attempt_to_lock flock lock ~max_retries =
  let sleep_duration = Time.Span.of_secs 0.1 in
  match Flock.lock_non_block flock lock with
  | Error e -> Fiber.return @@ Error e
  | Ok `Success -> Fiber.return (Ok `Success)
  | Ok `Failure ->
    if max_retries > 0
    then
      let* () = Scheduler.sleep sleep_duration in
      attempt_to_lock flock lock ~max_retries:(max_retries - 1)
    else Fiber.return (Ok `Failure)
;;

let with_flock lock_path ~f =
  let open Fiber.O in
  let parent = Path.parent_exn lock_path in
  Path.mkdir_p parent;
  let fd =
    Unix.openfile
      (Path.to_string lock_path)
      [ Unix.O_CREAT; O_WRONLY; O_SHARE_DELETE; Unix.O_CLOEXEC ]
      0o600
    |> Fd.unsafe_of_unix_file_descr
  in
  let flock = Flock.create fd in
  let max_retries = 49 in
  Fiber.finalize_now
    ~finally:(fun () -> Fd.close fd)
    (fun () ->
       attempt_to_lock flock Flock.Exclusive ~max_retries
       >>= function
       | Ok `Success ->
         Fiber.finalize_now
           (fun () ->
              Unix.ftruncate (Fd.unsafe_to_unix_file_descr fd) 0;
              Global_lock.write_pid fd;
              f ())
           ~finally:(fun () ->
             Fpath.unlink_no_err (Path.to_string lock_path);
             match Flock.unlock flock with
             | Ok () -> ()
             | Error ue ->
               Unix_error.Detailed.create ue ~syscall:"flock" ~arg:"unlock"
               |> Unix_error.Detailed.raise)
       | Ok `Failure ->
         let pid = Io.read_file_exn lock_path in
         User_error.raise
           ~hints:
             [ Pp.textf
                 "Another dune instance (pid %s) has locked the revision store. If this \
                  is happening in error, make sure to terminate that instance and re-run \
                  the command."
                 pid
             ]
           [ Pp.textf "Couldn't acquire revision store lock after %d attempts" max_retries
           ]
       | Error error ->
         User_error.raise
           [ Pp.textf
               "Failed to get a lock for the revision store at %s: %s"
               (Path.to_string_maybe_quoted lock_path)
               (Unix.error_message error)
           ])
;;

let failure_mode = Process.Failure_mode.Return
let output_limit = Sys.max_string_length
let make_stdout () = Process.Io.make_stdout ~output_on_success:Swallow ~output_limit

let env =
  (* to avoid Git translating its CLI *)
  Env.add Env.initial ~var:Env.Var._LC_ALL ~value:"C"
  (* to avoid prmompting for passwords *)
  |> Env.add ~var:(Env.Var.of_string "GIT_TERMINAL_PROMPT") ~value:"0"
;;

let git () = Vcs.git_for ~needed_for:"by dune package management to fetch git sources"

let with_specified_git_dir ~dir env =
  (* prevent Git from walking up the file system to find a potentially
     unrelated git directory, so we disable the walk up by setting
     the directory explicitely. *)
  Env.add env ~var:Env.Var._GIT_DIR ~value:(Path.to_string dir)
;;

module Git_error = struct
  type t =
    { dir : Path.t
    ; args : string list
    ; exit_code : int
    ; output : string list
    }

  let raise_code_error { dir; args; exit_code; output } =
    let git = git () in
    Code_error.raise
      "git returned non-zero exit code"
      [ "exit code", Dyn.int exit_code
      ; "dir", Path.to_dyn dir
      ; "git", Path.to_dyn git
      ; "args", Dyn.list Dyn.string args
      ; "output", Dyn.list Dyn.string output
      ]
  ;;
end

let run_with_env ~env { dir; _ } ~display args =
  let stdout_to = make_stdout () in
  let git = git () in
  let+ stderr, exit_code =
    Fiber.Temp.with_temp_file
      ~prefix:"dune"
      ~suffix:"run_with_env"
      ~dir:(Path.of_string (Filename.get_temp_dir_name ()))
      ~f:(function
        | Error exn -> raise exn
        | Ok path ->
          let+ (), exit_code =
            let stderr_to = Process.Io.file path Out in
            let env = with_specified_git_dir ~dir env in
            Process.run ~dir ~display ~stdout_to ~stderr_to ~env failure_mode git args
          in
          Io.read_file_exn path, exit_code)
  in
  match exit_code with
  | 0 -> Ok ()
  | 129
    when String.starts_with ~prefix:"error: unknown option `no-write-fetch-head'" stderr
    ->
    User_error.raise
      [ User_message.command
          "Your git version doesn't support the '--no-write-fetch-head' flag. The \
           minimum supported version is Git 2.29."
      ]
      ~hints:[ User_message.command "Please update your git version." ]
  | _ -> Error { Git_error.dir; args; exit_code; output = [ stderr ] }
;;

let run_capture_lines { dir; _ } ~display args =
  let git = git () in
  let+ output, exit_code =
    Process.run_capture_lines ~dir ~display ~env failure_mode git args
  in
  if exit_code = 0 then Ok output else Error { Git_error.dir; args; exit_code; output }
;;

let rev_parse { git_repo; _ } rev =
  match Dune_git2.Repo.revparse_commit git_repo rev with
  | Some _ as res -> res
  | None ->
    Dune_git2.Repo.odb_refresh git_repo;
    Dune_git2.Repo.revparse_commit git_repo rev
;;

(* Regex matching characters invalid in git refs or Windows filenames.
   We keep alphanumeric and hyphen, replacing everything else with underscore. *)
let url_escape_re = Re.(compile (compl [ rg 'a' 'z'; rg 'A' 'Z'; rg '0' '9'; char '-' ]))
let escape_url_for_ref url = Re.replace_string url_escape_re ~by:"_" url

(* Create a ref for a fetched object so git can use it for negotiation.
   Refs are namespaced by URL: refs/dune-pkg/<escaped-url>/<object-hash>.
   This allows us to use --negotiation-tip during fetch to only send
   refs relevant to the remote being fetched from. *)
let add_object_ref { git_repo; _ } ~negotiation_ref_prefix obj =
  let hex = Object.to_hex obj in
  let name = sprintf "%s/%s" negotiation_ref_prefix hex in
  match Dune_git2.Repo.reference_create_force git_repo ~name ~target:obj with
  | Ok () -> ()
  | Error msg ->
    Log.info
      "Rev_store: failed to create negotiation ref"
      [ "object", Dyn.string hex; "error", Dyn.string msg ]
;;

let object_exists_no_lock { git_repo; _ } obj = Dune_git2.Repo.odb_exists git_repo obj

let object_exists ({ present_objects; _ } as t) obj =
  match Table.find present_objects obj with
  | Some () -> true
  | None ->
    let res = object_exists_no_lock t obj in
    if res then Table.set present_objects obj ();
    res
;;

let resolve_object t hash =
  with_mutex t hash ~f:(fun () -> Fiber.return (object_exists t hash))
  >>| function
  | false -> None
  | true -> Some hash
;;

let check_not_cancelled () =
  match Process.Build.get () with
  | Some build when Fiber.Cancel.fired (Process.Build.cancellation build) ->
    raise Scheduler.Run.Build_cancelled
  | _ -> ()
;;

let load_or_create ~dir =
  let lock = lock_path dir in
  let* () = Fiber.return () in
  let+ git_repo =
    with_flock lock ~f:(fun () ->
      match Fpath.mkdir_p (Path.to_string dir) with
      | `Already_exists ->
        check_not_cancelled ();
        (match Dune_git2.Repo.open_ (Path.to_string dir) with
         | Ok repo -> Fiber.return repo
         | Error _ ->
           let command = sprintf "rm -rf %s" (Path.to_string_maybe_quoted dir) in
           let hints =
             [ Pp.text "Try deleting the folder with"; User_message.command command ]
           in
           User_error.raise
             ~hints
             [ Pp.text
                 "The folder at the revision store location is not a valid bare git \
                  repository."
             ])
      | `Created ->
        let initialized = ref false in
        Fiber.finalize_now
          ~finally:(fun () ->
            if not !initialized then Path.rm_rf ~allow_external:true dir)
          (fun () ->
             check_not_cancelled ();
             match Dune_git2.Repo.init_bare (Path.to_string dir) with
             | Ok repo ->
               initialized := true;
               Fiber.return repo
             | Error msg ->
               Code_error.raise
                 "libgit2 failed to initialize bare repository"
                 [ "dir", Path.to_dyn dir; "error", Dyn.string msg ])
      | exception Unix.Unix_error (e, x, y) ->
        User_error.raise
          [ Pp.textf "%s isn't a directory" (Path.to_string_maybe_quoted dir)
          ; Pp.textf "reason: %s" (Unix_error.Detailed.to_string_hum (e, x, y))
          ]
          ~hints:[ Pp.text "delete this file or check its permissions" ])
  in
  { dir
  ; git_repo
  ; remotes = Table.create (module String) 4
  ; present_objects = Table.create (module Object) 16
  ; object_mutexes = Table.create (module Object) 16
  }
;;

let fetch_allow_failure ~env repo ~url obj =
  with_mutex repo obj ~f:(fun () ->
    match object_exists repo obj with
    | true -> Fiber.return `Fetched
    | false ->
      let negotiation_ref_prefix = escape_url_for_ref url |> sprintf "refs/dune-pkg/%s" in
      let env =
        Env.add env ~var:(Env.Var.of_string "GIT_CONFIG_PARAMETERS") ~value:"'gc.auto=0'"
      in
      run_with_env
        ~env
        repo
        ~display:!Clflags.display
        [ "fetch"
        ; "--no-write-fetch-head"
        ; sprintf "--negotiation-tip=%s/*" negotiation_ref_prefix
        ; url
        ; Object.to_hex obj
        ]
      >>| (function
       | Ok () ->
         Dune_git2.Repo.odb_refresh repo.git_repo;
         Table.set repo.present_objects obj ();
         (* Create ref so git can negotiate with it on future fetches *)
         add_object_ref repo ~negotiation_ref_prefix obj;
         `Fetched
       | Error { Git_error.exit_code; output; _ } when exit_code = 128 ->
         `Not_found output
       | Error git_error -> Git_error.raise_code_error git_error))
;;

let fetch ~env repo ~url obj =
  fetch_allow_failure ~env repo ~url obj
  >>| function
  | `Fetched -> ()
  | `Not_found output ->
    User_error.raise
      ([ Pp.textf
           "Dune was unable to fetch %S from %S due to the following git fetch error:"
           (Object.to_hex obj)
           url
       ]
       @ List.map ~f:Pp.verbatim output)
;;

module At_rev = struct
  type repo = t

  type t =
    { repo : repo
    ; revision : Object.t
    ; root_tree : Object.t
    ; submodules : t Path.Local.Map.t
    }

  let equal x y = Object.equal x.revision y.revision
  let rev t = t.revision

  module Config = struct
    type bindings = string * string

    type section =
      { name : string
      ; arg : string option
      ; bindings : bindings list
      }

    type t = section list

    let parse line =
      let open Option.O in
      let* key, value = String.lsplit2 ~on:'=' line in
      let+ section, key = String.lsplit2 ~on:'.' key in
      let arg, binding =
        match String.rsplit2 ~on:'.' key with
        | None -> None, key
        | Some (arg, binding) -> Some arg, binding
      in
      section, arg, binding, value
    ;;

    let parse_blob contents : t =
      let entries =
        match Dune_git2.parse_config_blob contents with
        | Ok entries -> entries
        | Error msg ->
          Code_error.raise "Couldn't parse git config blob" [ "error", Dyn.string msg ]
      in
      let sections = Table.create (module String) 8 in
      let order = ref [] in
      List.iter entries ~f:(fun (full_section, key, value) ->
        let key = String.lowercase_ascii key in
        match Table.find sections full_section with
        | Some bindings -> Table.set sections full_section ((key, value) :: bindings)
        | None ->
          order := full_section :: !order;
          Table.set sections full_section [ key, value ]);
      List.rev !order
      |> List.map ~f:(fun full_section ->
        let name, arg =
          match String.lsplit2 full_section ~on:'.' with
          | None -> String.lowercase_ascii full_section, None
          | Some (sec, arg) -> String.lowercase_ascii sec, Some arg
        in
        (* Bindings are stored newest-first so [List.find_map] is last-wins. *)
        { name; arg; bindings = Table.find_exn sections full_section })
    ;;
  end

  module Submodule = struct
    (* a submodule in [.gitmodules] can also have a [branch] but given we only
       need to resolve the commit object, we don't have to care about the
       tracking branch *)
    type t =
      { path : Path.Local.t
      ; source : string
      }

    let parse repo ~root_tree =
      match
        Dune_git2.Repo.tree_read_blob_bypath
          repo.git_repo
          ~tree:root_tree
          ~path:".gitmodules"
      with
      | None -> []
      | Some blob ->
        let cfg = Config.parse_blob blob in
        List.filter_map cfg ~f:(function
          | { Config.name = "submodule"; arg = _; bindings } ->
            let find_key key (k, v) =
              match String.equal k key with
              | true -> Some v
              | false -> None
            in
            let path = List.find_map bindings ~f:(find_key "path") in
            let url = List.find_map bindings ~f:(find_key "url") in
            (match path, url with
             | Some path, Some source ->
               (* CR-rginberg: we need to handle submodule paths that try to escape
                  the repo *)
               let path = Path.Local.of_string path in
               Some { path; source }
             | _, _ ->
               (* CR-Leonidas-from-XIV: Loc.t for the .gitmodules? *)
               User_error.raise
                 ~hints:[ Pp.text "Make sure all git submodules specify path & url" ]
                 [ Pp.text "Submodule definition missing path or url" ])
          | _otherwise -> None)
    ;;
  end

  let rec of_rev repo ~revision =
    let root_tree =
      match Dune_git2.Repo.commit_tree_id repo.git_repo revision with
      | Ok tree -> tree
      | Error msg ->
        Code_error.raise
          "libgit2 failed to lookup commit tree"
          [ "revision", Object.to_dyn revision; "error", Dyn.string msg ]
    in
    let submodule_defs = Submodule.parse repo ~root_tree in
    let+ submodules =
      match submodule_defs with
      | [] -> Fiber.return Path.Local.Map.empty
      | _ :: _ ->
        let by_path =
          List.fold_left
            submodule_defs
            ~init:Path.Local.Map.empty
            ~f:(fun acc ({ Submodule.path; _ } as s) -> Path.Local.Map.set acc path s)
          |> Path.Local.Map.values
        in
        (* It's not safe to do a parallel map because fetching may update shared state *)
        Fiber.sequential_map by_path ~f:(fun { Submodule.path; source } ->
          match
            Dune_git2.Repo.tree_entry_kind
              repo.git_repo
              ~tree:root_tree
              ~path:(Path.Local.to_string path)
          with
          | Some (Commit sub_rev) ->
            let* () = fetch ~env repo ~url:source sub_rev in
            let+ sub_at_rev = of_rev repo ~revision:sub_rev in
            path, sub_at_rev
          | _ ->
            User_error.raise
              ~hints:
                [ Pp.text
                    "Make sure the submodule is initialized and committed in the source \
                     repository"
                ]
              [ Pp.textf
                  "Submodule definition %s references non-existing path %s in repo"
                  source
                  (Path.Local.to_string path)
              ])
        >>| Path.Local.Map.of_list_exn
    in
    { repo; revision; root_tree; submodules }
  ;;

  let rec resolve_submodule t ~prefix path =
    if Path.Local.Map.is_empty t.submodules
    then t, prefix, path
    else (
      let rec find_prefix p =
        match Path.Local.Map.find t.submodules p with
        | Some sub -> Some (p, sub)
        | None ->
          (match Path.Local.parent p with
           | None -> None
           | Some parent -> find_prefix parent)
      in
      match find_prefix path with
      | None -> t, prefix, path
      | Some (sub_path, sub) ->
        let rel = Path.Local.descendant path ~of_:sub_path |> Option.value_exn in
        resolve_submodule sub ~prefix:(Path.Local.append prefix sub_path) rel)
  ;;

  let content t path =
    let target, _prefix, rel_path = resolve_submodule t ~prefix:Path.Local.root path in
    if Path.Local.is_root rel_path
    then Fiber.return None
    else
      Dune_git2.Repo.tree_read_blob_bypath
        target.repo.git_repo
        ~tree:target.root_tree
        ~path:(Path.Local.to_string rel_path)
      |> Fiber.return
  ;;

  let stat t path =
    let target, _prefix, rel_path = resolve_submodule t ~prefix:Path.Local.root path in
    if Path.Local.is_root rel_path
    then Some `Dir
    else (
      match
        Dune_git2.Repo.tree_entry_kind
          target.repo.git_repo
          ~tree:target.root_tree
          ~path:(Path.Local.to_string rel_path)
      with
      | Some (Blob _) -> Some `File
      | Some (Tree _) -> Some `Dir
      | Some (Commit _) | None -> None)
  ;;

  let readdir t path =
    let target, _prefix, rel_path = resolve_submodule t ~prefix:Path.Local.root path in
    Dune_git2.Repo.tree_list_immediate
      target.repo.git_repo
      ~tree:target.root_tree
      ~path:(Path.Local.to_string rel_path)
    |> List.filter_map ~f:(fun (name, kind) ->
      let open Option.O in
      let* fname = Filename.of_string name in
      match kind with
      | Dune_git2.Blob _ -> Some (fname, `File)
      | Tree _ -> Some (fname, `Dir)
      | Commit _ ->
        let entry_path = Path.Local.relative rel_path name in
        if Path.Local.Map.mem target.submodules entry_path
        then Some (fname, `Dir)
        else None)
  ;;

  let rec collect_recursive t ~prefix path acc =
    let blobs, commits =
      Dune_git2.Repo.tree_list_blobs_recursive
        t.repo.git_repo
        ~tree:t.root_tree
        ~path:(Path.Local.to_string path)
    in
    let acc =
      List.fold_left blobs ~init:acc ~f:(fun acc (rel_str, hash) ->
        let rel = Path.Local.of_string rel_str in
        let full = Path.Local.append prefix rel in
        File.Set.add acc { File.path = full; hash })
    in
    if Path.Local.Map.is_empty t.submodules
    then acc
    else
      List.fold_left commits ~init:acc ~f:(fun acc (commit_str, _oid) ->
        let commit_path = Path.Local.of_string commit_str in
        match Path.Local.Map.find t.submodules commit_path with
        | None -> acc
        | Some sub ->
          collect_recursive
            sub
            ~prefix:(Path.Local.append prefix commit_path)
            Path.Local.root
            acc)
  ;;

  let directory_entries t ~recursive path =
    let target, prefix, rel_path = resolve_submodule t ~prefix:Path.Local.root path in
    if recursive
    then collect_recursive target ~prefix rel_path File.Set.empty
    else
      Dune_git2.Repo.tree_list_immediate
        target.repo.git_repo
        ~tree:target.root_tree
        ~path:(Path.Local.to_string rel_path)
      |> List.fold_left ~init:File.Set.empty ~f:(fun acc (name, kind) ->
        match kind with
        | Dune_git2.Blob hash ->
          File.Set.add acc { File.path = Path.Local.relative path name; hash }
        | Tree _ | Commit _ -> acc)
  ;;

  let opam_package_versions t ~pkg_name =
    if Path.Local.Map.is_empty t.submodules
    then
      Dune_git2.Repo.opam_package_versions t.repo.git_repo ~tree:t.root_tree ~pkg_name
      |> List.map ~f:(fun (ver_dir, hash) ->
        let path =
          Path.Local.L.relative Path.Local.root [ "packages"; pkg_name; ver_dir; "opam" ]
        in
        ver_dir, { File.path; hash })
    else (
      let pkg_root = Path.Local.L.relative Path.Local.root [ "packages"; pkg_name ] in
      directory_entries t ~recursive:true pkg_root
      |> File.Set.to_list
      |> List.filter_map ~f:(fun file ->
        let path = File.path file in
        let open Option.O in
        Path.Local.basename_opt path
        >>= fun basename ->
        match Filename.to_string basename with
        | "opam" ->
          let+ parent = Path.Local.parent path in
          Path.Local.basename parent |> Filename.to_string, file
        | _ -> None))
  ;;

  let rec collect_checkouts t ~prefix acc =
    let acc = (prefix, t.root_tree) :: acc in
    Path.Local.Map.foldi t.submodules ~init:acc ~f:(fun sub_path sub acc ->
      collect_checkouts sub ~prefix:(Path.Local.append prefix sub_path) acc)
  ;;

  let check_out t ~target =
    let temp_dir =
      Temp_dir.dir_for_target
        ~target
        ~prefix:"rev-store"
        ~suffix:(Object.to_hex t.revision)
    in
    Fiber.finalize_now ~finally:(fun () -> Temp.destroy Dir temp_dir)
    @@ fun () ->
    let target_in_temp_dir = Path.relative temp_dir "dir" in
    let repo_path = Path.to_string t.repo.dir in
    let items =
      collect_checkouts t ~prefix:Path.Local.root []
      |> List.rev
      |> List.map ~f:(fun (sub_path, tree) ->
        Path.append_local target_in_temp_dir sub_path |> Path.to_string, tree)
      |> Array.of_list
    in
    let+ () =
      Scheduler.async_exn (fun () ->
        match Dune_git2.checkout_trees ~repo_path items with
        | Ok () -> ()
        | Error msg ->
          Code_error.raise
            "libgit2 checkout_trees failed"
            [ "repo", Path.to_dyn t.repo.dir
            ; "revision", Object.to_dyn t.revision
            ; "target", Path.to_dyn target
            ; "error", Dyn.string msg
            ])
    in
    Unix.rename (Path.to_string target_in_temp_dir) (Path.to_string target)
  ;;
end

let remote =
  let hash = Re.(rep1 alnum) in
  let head_mark, head = Re.mark (Re.str "HEAD") in
  let ref = Re.(group (seq [ str "refs/"; rep1 any ])) in
  let re = Re.(compile @@ seq [ bol; group hash; rep1 space; alt [ head; ref ] ]) in
  fun t ~loc:url_loc ~url ->
    let f url =
      let command = [ "ls-remote"; url ] in
      let refs =
        Memo.lazy_ ~name:"rev-store-remote-refs" (fun () ->
          Memo.of_reproducible_fiber
          @@
          let+ hits =
            run_capture_lines t ~display:!Clflags.display command
            >>| function
            | Ok lines -> lines
            | Error git_error ->
              (match git_error.exit_code with
               | 128 ->
                 User_error.raise
                   ~loc:url_loc
                   ~hints:
                     [ Pp.textf
                         "Check that this Git URL in the project configuration is \
                          correct: %S"
                         url
                     ]
                   [ Pp.text "Failed to run external command:"
                   ; User_message.command (sprintf "git ls-remote %S" url)
                   ]
               | _ -> Git_error.raise_code_error git_error)
          in
          let default_branch, refs =
            List.fold_left hits ~init:(None, []) ~f:(fun (default_branch, refs) line ->
              match Re.exec_opt re line with
              | None -> default_branch, refs
              | Some group ->
                let hash = Re.Group.get group 1 |> Object.of_sha1 |> Option.value_exn in
                if Re.Mark.test group head_mark
                then Some hash, refs
                else (
                  let name = Re.Group.get group 2 in
                  let entry = name, hash in
                  default_branch, entry :: refs))
          in
          default_branch, String.Map.of_list_exn refs)
      in
      let refs = Memo.run (Memo.Lazy.force refs) in
      { Remote.url; default_branch = refs >>| fst; refs = refs >>| snd }
    in
    Table.find_or_add t.remotes ~f url
;;

let fetch_resolved t (remote : Remote.t) revision =
  let* () = fetch ~env t ~url:remote.url revision in
  At_rev.of_rev t ~revision
;;

let resolve_revision t (remote : Remote.t) ~revision =
  let* refs = remote.refs in
  let obj =
    match String.Map.find refs revision with
    | Some _ as obj -> obj
    | None ->
      (* revision was not found as-is, try formatting as branch/tag *)
      let lookup_in format = String.Map.find refs (sprintf format revision) in
      let as_branch = lookup_in "refs/heads/%s" in
      let as_tag = lookup_in "refs/tags/%s" in
      (match as_branch, as_tag with
       | (Some _ as obj), None -> obj
       | None, (Some _ as obj) -> obj
       | None, None -> None
       | Some branch_obj, Some tag_obj ->
         (match Object.equal branch_obj tag_obj with
          | true -> Some branch_obj
          | false ->
            let hints =
              [ Pp.textf "If you want to specify a tag use refs/tags/%s" revision
              ; Pp.textf "If you want to specify a branch use refs/branches/%s" revision
              ]
            in
            User_error.raise
              ~hints
              [ Pp.textf "Reference %S in remote %S is ambiguous" revision remote.url ]))
  in
  match obj with
  | Some obj as s ->
    let+ () = fetch ~env t ~url:remote.url obj in
    s
  | None ->
    (match rev_parse t revision with
     | None -> Fiber.return None
     | Some obj -> resolve_object t obj)
;;

let fetch_object ?(env = env) t (remote : Remote.t) revision =
  fetch_allow_failure ~env t ~url:remote.url revision
  >>= function
  | `Not_found git_output -> Fiber.return (Error git_output)
  | `Fetched -> At_rev.of_rev t ~revision >>| Result.ok
;;

let content_of_files t files =
  match files with
  | [] -> Fiber.return []
  | _ :: _ ->
    let oids = List.map files ~f:File.hash |> Array.of_list in
    (match Dune_git2.Repo.read_blobs t.git_repo oids with
     | Ok contents -> Fiber.return (Array.to_list contents)
     | Error idx ->
       Code_error.raise
         "content_of_files failed"
         [ "index", Dyn.int idx; "files", Dyn.(list File.to_dyn) files ])
;;

let git_repo_dir =
  lazy
    (let dir = Path.relative (Lazy.force Dune_util.cache_root_dir) "git-repo" in
     Log.info "Git repository cache location" [ "dir", Path.to_dyn dir ];
     dir)
;;

let get =
  let lazy_ =
    Memo.lazy_ ~name:"rev-store" (fun () ->
      Memo.of_reproducible_fiber (load_or_create ~dir:(Lazy.force git_repo_dir)))
  in
  Memo.run (Memo.Lazy.force lazy_)
;;

module For_tests = struct
  let load_or_create = load_or_create
end
