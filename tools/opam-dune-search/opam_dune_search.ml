open Stdune
open Dune_pkg
open Fiber.O
module Scheduler = Dune_scheduler.Scheduler
module Process = Dune_engine.Process

let public_repo = "https://opam.ocaml.org"
let default_output = ".scratch/corpus"
let search_batch_size = 128

type operation =
  | Sync
  | Search of
      { args : string list
      ; refresh : bool
      ; no_sync : bool
      }

type options =
  { output : string
  ; repo : string option
  ; jobs : int
  ; includes : string list
  ; packages : string list
  }

type corpus =
  { output : Path.t
  ; state : Path.t
  ; done_dir : Path.t
  ; by_checksum : Path.t
  ; failed_dir : Path.t
  ; include_globs : Dune_lang.Glob.t list
  }

type release =
  { pkg : OpamPackage.t
  ; name : string
  ; url : OpamUrl.t
  ; mirrors : OpamUrl.t list
  ; checksum : Checksum.t
  ; hashes : OpamHash.t list
  }

type group =
  { checksum : Checksum.t
  ; checksum_str : string
  ; representative : release
  ; releases : release list
  }

let default_files =
  Filename.Set.of_list
    [ Filename.dune; Filename.dune_project; Filename.dune_workspace; Filename.dune_file ]
;;

let selected_file ~include_globs name =
  Filename.Set.mem default_files name
  ||
  let name = Filename.to_string name in
  List.exists include_globs ~f:(fun glob -> Dune_lang.Glob.test glob name)
;;

let canonical_path path =
  let str = Path.to_string path in
  (try Unix.realpath str with
   | Unix.Unix_error _ -> Path.to_absolute_filename path)
  |> Path.External.of_string
;;

let copy_selected_files ~include_globs ~src ~dst =
  let root_abs = canonical_path src in
  let chmod = Permissions.(add (read + write)) in
  let resolve_entry src_entry = function
    | (Unix.S_DIR | S_REG) as kind -> Some (kind, src_entry)
    | S_LNK ->
      (match Fpath.follow_symlink (Path.to_string src_entry) with
       | Error _ -> None
       | Ok resolved ->
         let path = Path.of_string_allow_outside_workspace resolved in
         let abs = canonical_path path in
         if
           Path.External.equal root_abs abs
           || Path.External.is_descendant abs ~of_:root_abs
         then (
           match Unix.stat (Path.External.to_string abs) with
           | { st_kind = (S_REG | S_DIR) as kind; _ } -> Some (kind, path)
           | _ -> None
           | exception Unix.Unix_error _ -> None)
         else None)
    | _ -> None
  in
  let rec loop ~visited ~src ~dst =
    match Path.readdir_unsorted_with_kinds src with
    | Error e -> Unix_error.Detailed.raise e
    | Ok entries ->
      List.iter entries ~f:(fun (name, kind) ->
        let src_entry = Path.relative_fname src name in
        let dst_entry = Path.relative_fname dst name in
        match resolve_entry src_entry kind with
        | Some (S_DIR, dir) ->
          let dir_abs = canonical_path dir in
          if not (Path.External.Set.mem visited dir_abs)
          then
            loop ~visited:(Path.External.Set.add visited dir_abs) ~src:dir ~dst:dst_entry
        | Some (S_REG, file) when selected_file ~include_globs name ->
          Path.mkdir_p dst;
          Io.copy_file_exn ~overwrite:false ~chmod ~src:file ~dst:dst_entry ()
        | _ -> ())
  in
  loop ~visited:(Path.External.Set.singleton root_abs) ~src ~dst
;;

let with_temp_dir parent f =
  let dir = Temp.temp_in_dir Dir ~dir:parent ~prefix:"sync" ~suffix:"tmp" in
  Fiber.finalize_now ~finally:(fun () -> Temp.destroy Dir dir) (fun () -> f dir)
;;

let fetch_error : Fetch.failure -> string = function
  | Checksum_mismatch actual ->
    sprintf "checksum mismatch (got %s)" (Checksum.to_string actual)
  | Unavailable None -> "download unavailable"
  | Unavailable (Some message) -> User_message.to_string message
;;

let exception_message (exn : Exn_with_backtrace.t) =
  match exn.exn with
  | User_error.E message -> User_message.to_string message
  | exn -> Printexc.to_string exn
;;

let rec fetch_first ~target ~checksum ~errors = function
  | [] ->
    let errors = List.rev errors in
    Fiber.return (Error (String.concat ~sep:"; " errors))
  | (url : OpamUrl.t) :: rest ->
    let* result = Fetch.fetch ~unpack:false ~checksum ~target ~url:(Loc.none, url) in
    (match result with
     | Ok () -> Fiber.return (Ok ())
     | Error error ->
       let error = sprintf "%s: %s" (OpamUrl.to_string url) (fetch_error error) in
       let rest = List.filter rest ~f:(fun other -> not (OpamUrl.equal url other)) in
       fetch_first ~target ~checksum ~errors:(error :: errors) rest)
;;

let load_repo ~state ~refresh ~no_sync = function
  | Some path -> Fiber.return (Opam_repo.of_opam_repo_dir_path Loc.none path)
  | None ->
    let cached = Path.relative state "opam-repository" in
    let has_cached =
      Fpath.is_directory (Path.to_string (Path.relative cached "packages"))
    in
    (match has_cached, no_sync, refresh with
     | true, true, _ | true, false, false ->
       Fiber.return (Opam_repo.of_opam_repo_dir_path Loc.none cached)
     | false, true, _ ->
       User_error.raise
         [ Pp.text
             "No cached opam index found. Run sync or search without --no-sync first, or \
              pass --repo."
         ]
     | false, false, _ | true, false, true ->
       with_temp_dir state (fun temp ->
         let archive = Path.relative temp "index.tar.gz" in
         let unpacked = Path.relative temp "opam-repository" in
         let url = OpamUrl.of_string (public_repo ^ "/index.tar.gz") in
         let* result =
           Fetch.fetch ~unpack:false ~checksum:None ~target:archive ~url:(Loc.none, url)
         in
         match result with
         | Error error -> User_error.raise [ Pp.text (fetch_error error) ]
         | Ok () ->
           let+ extract_result =
             Archive_driver.extract Archive_driver.tar ~archive ~target:unpacked
           in
           (match extract_result with
            | Error () -> User_error.raise [ Pp.text "could not extract opam index" ]
            | Ok () ->
              Path.rm_rf ~chmod:true ~allow_external:true cached;
              Fpath.rename_exn (Path.to_string unpacked) (Path.to_string cached);
              Opam_repo.of_opam_repo_dir_path Loc.none cached)))
;;

let report_gap gaps name reason =
  Option.iter gaps ~f:(fun gaps ->
    let reason = String.split_lines reason |> String.concat ~sep:" " in
    Printf.fprintf gaps "%s\t%s\n%!" name reason)
;;

let rec load_latest_non_avoid ~fallback = function
  | [] -> Fiber.return fallback
  | (_, key) :: rest ->
    let* pkg = Opam_repo.load_version key in
    (match pkg with
     | None -> load_latest_non_avoid ~fallback rest
     | Some pkg ->
       let opam = Resolved_package.opam_file pkg in
       let avoid =
         OpamFile.OPAM.has_flag Pkgflag_AvoidVersion opam
         || OpamFile.OPAM.has_flag Pkgflag_Deprecated opam
       in
       if avoid
       then (
         let fallback = Option.value fallback ~default:pkg in
         load_latest_non_avoid ~fallback:(Some fallback) rest)
       else Fiber.return (Some pkg))
;;

let load_releases repo ~package_globs ~gaps =
  let names = Opam_repo.packages_in_repo repo in
  let names =
    match package_globs with
    | [] -> names
    | globs ->
      List.filter names ~f:(fun name ->
        let name = OpamPackage.Name.to_string name in
        List.exists globs ~f:(fun glob -> Dune_lang.Glob.test glob name))
  in
  Fiber.sequential_map names ~f:(fun name ->
    let+ result =
      Fiber.collect_errors (fun () ->
        Opam_repo.all_packages_versions_map [ repo ] name
        |> OpamPackage.Version.Map.bindings
        |> List.rev
        |> load_latest_non_avoid ~fallback:None)
    in
    match result with
    | Error errors ->
      List.iter errors ~f:(fun error ->
        report_gap gaps (OpamPackage.Name.to_string name) (exception_message error));
      None
    | Ok None -> None
    | Ok (Some resolved) ->
      let pkg = Resolved_package.package resolved in
      let name = OpamPackage.to_string pkg in
      let skip reason =
        report_gap gaps name reason;
        None
      in
      (match OpamFile.OPAM.url (Resolved_package.opam_file resolved) with
       | None -> skip "no source URL"
       | Some source ->
         let url = OpamFile.URL.url source in
         (match OpamHash.sort (OpamFile.URL.checksum source) with
          | [] -> skip "no source checksum"
          | hash :: _ as hashes ->
            let checksum = Checksum.of_opam_hash hash in
            let mirrors = OpamFile.URL.mirrors source in
            Some { pkg; name; url; mirrors; checksum; hashes })))
  >>| List.filter_opt
;;

let compare_representative
      { pkg = pkg_a; name = name_a; _ }
      { pkg = pkg_b; name = name_b; _ }
  =
  let open Ordering.O in
  let pkg_a = OpamPackage.name_to_string pkg_a in
  let pkg_b = OpamPackage.name_to_string pkg_b in
  let= () = Int.compare (String.length pkg_a) (String.length pkg_b) in
  let= () = String.compare pkg_a pkg_b in
  String.compare name_a name_b
;;

let unpack ~temp ~official releases checksum =
  let archive = Path.relative temp "archive" in
  let target = Path.relative temp "source" in
  let upstream =
    List.concat_map releases ~f:(fun { url; mirrors; _ } -> url :: mirrors)
    |> List.filter ~f:(fun (url : OpamUrl.t) ->
      match url.backend with
      | `http -> true
      | _ -> false)
  in
  let cache =
    if official
    then
      List.concat_map releases ~f:(fun { hashes; _ } -> hashes)
      |> List.map ~f:(fun hash ->
        let path = String.concat ~sep:"/" (OpamHash.to_path hash) in
        OpamUrl.of_string (public_repo ^ "/cache/" ^ path))
    else []
  in
  match cache @ upstream with
  | [] -> Fiber.return (Error "no HTTP(S) archive URL")
  | urls ->
    let* result = fetch_first ~target:archive ~checksum:(Some checksum) ~errors:[] urls in
    (match result with
     | Error _ as error -> Fiber.return error
     | Ok () ->
       let driver =
         List.find_map upstream ~f:(fun url ->
           Archive_driver.choose_for_filename (OpamUrl.base_url url))
         |> Option.value ~default:Archive_driver.tar
       in
       let+ result = Archive_driver.extract driver ~archive ~target in
       (match result with
        | Ok () -> Ok target
        | Error () -> Error "could not extract archive"))
;;

let find_cached { output; done_dir; by_checksum; _ } ~checksum_str =
  match Io.read_file (Path.relative by_checksum checksum_str) with
  | Error _ -> None
  | Ok dir_name ->
    let valid =
      Fpath.is_directory (Path.to_string (Path.relative output dir_name))
      &&
      match Io.read_file (Path.relative done_dir dir_name) with
      | Ok contents -> String.equal contents checksum_str
      | Error _ -> false
    in
    Option.some_if valid dir_name
;;

let publish corpus ~temp ~source ~checksum_str { name; _ } =
  let { output; done_dir; by_checksum; failed_dir; include_globs; _ } = corpus in
  let staging = Path.relative temp "staging" in
  let target = Path.relative output name in
  let marker = Path.relative done_dir name in
  Path.mkdir_p staging;
  copy_selected_files ~include_globs ~src:source ~dst:staging;
  Fpath.unlink_no_err (Path.to_string marker);
  Path.rm_rf ~chmod:true ~allow_external:true target;
  Fpath.rename_exn (Path.to_string staging) (Path.to_string target);
  Io.write_file_exn marker checksum_str;
  Io.write_file_exn (Path.relative by_checksum checksum_str) name;
  Fpath.unlink_no_err (Path.to_string (Path.relative failed_dir checksum_str));
  name
;;

let sync_group corpus ~official { checksum; checksum_str; representative; releases } =
  let { state; _ } = corpus in
  with_temp_dir state (fun temp ->
    let+ source = unpack ~temp ~official releases checksum in
    match source with
    | Error _ as error -> error
    | Ok source -> Ok (publish corpus ~temp ~source ~checksum_str representative))
;;

let batches dirs ~size =
  let rec loop batch remaining acc = function
    | [] -> List.rev (if List.is_empty batch then acc else List.rev batch :: acc)
    | dir :: rest ->
      let batch = dir :: batch in
      if remaining = 1
      then loop [] size (List.rev batch :: acc) rest
      else loop batch (remaining - 1) acc rest
  in
  loop [] size [] dirs
;;

let flush_file_to channel path =
  Io.with_file_in_exn ~binary:true path ~f:(fun input ->
    try
      Io.copy_channels input channel;
      flush channel
    with
    | Sys_error _ -> exit 0)
;;

let run_rg ~state ~rg ~args ~capture_stdout roots =
  with_temp_dir state (fun temp ->
    let stdout_file = Path.relative temp "rg.stdout" in
    let stderr_file = Path.relative temp "rg.stderr" in
    let stdout_to =
      if capture_stdout then Process.Io.file stdout_file Out else Process.Io.null Out
    in
    let+ (), code =
      Process.run
        Return
        ~display:Quiet
        ~stdout_to
        ~stderr_to:(Process.Io.file stderr_file Out)
        rg
        ([ "--hidden"; "--no-ignore"; "--threads=1" ] @ args @ roots)
    in
    if capture_stdout then flush_file_to stdout stdout_file;
    flush_file_to stderr stderr_file;
    code)
;;

let validate_rg ~state ~rg ~args =
  with_temp_dir state (fun temp ->
    let empty_dir = Path.relative temp "empty" in
    Path.mkdir_p empty_dir;
    let+ code =
      run_rg ~state ~rg ~args ~capture_stdout:false [ Path.to_string empty_dir ]
    in
    match code with
    | 0 | 1 -> Ok ()
    | _ -> Error code)
;;

let search_batch { output; state; _ } ~rg ~args dir_names =
  let roots =
    List.map dir_names ~f:(fun dir_name ->
      Path.relative output dir_name |> Path.to_string)
  in
  run_rg ~state ~rg ~args ~capture_stdout:true roots
;;

let write_manifest ~state entries =
  let sorted = List.sort entries ~compare:(fun (a, _) (b, _) -> String.compare a b) in
  Io.with_file_out (Path.relative state "manifest.tsv") ~f:(fun out ->
    List.iter sorted ~f:(fun (dir_name, releases) ->
      let names =
        List.map releases ~f:(fun { name; _ } -> name)
        |> List.sort ~compare:String.compare
        |> String.concat ~sep:","
      in
      Printf.fprintf out "%s\t%s\n" dir_name names))
;;

let run_operation operation corpus ~package_globs ~repo ~jobs gaps =
  let { output; state; done_dir; by_checksum; failed_dir; _ } = corpus in
  let query, refresh, no_sync, retry_failed =
    match operation with
    | Sync -> None, true, false, true
    | Search { args; refresh; no_sync } ->
      (match Bin.which ~path:(Env_path.path Env.initial) "rg" with
       | Some rg -> Some (rg, args), refresh, no_sync, false
       | None -> User_error.raise [ Pp.text "Install ripgrep (rg) to search the corpus." ])
  in
  let* rg_valid =
    match query with
    | None -> Fiber.return (Ok ())
    | Some (rg, args) -> validate_rg ~state ~rg ~args
  in
  match rg_valid with
  | Error code -> Fiber.return code
  | Ok () ->
    Path.mkdir_p done_dir;
    Path.mkdir_p by_checksum;
    Path.mkdir_p failed_dir;
    let official = Option.is_none repo in
    let* repo = load_repo ~state ~refresh ~no_sync repo in
    let* releases = load_releases repo ~package_globs ~gaps in
    let groups =
      List.fold_left
        releases
        ~init:Checksum.Map.empty
        ~f:(fun groups ({ checksum; _ } as release : release) ->
          Checksum.Map.update groups checksum ~f:(function
            | None -> Some [ release ]
            | Some releases -> Some (release :: releases)))
      |> Checksum.Map.to_list
      |> List.map ~f:(fun (checksum, releases) ->
        let releases = List.sort releases ~compare:compare_representative in
        let representative = List.hd releases in
        { checksum; checksum_str = Checksum.to_string checksum; representative; releases })
    in
    let total = List.length groups in
    if Option.is_none query
    then
      Printf.printf
        "Selected %d releases in %d archive groups\n%!"
        (List.length releases)
        total;
    let ready = ref [] in
    let pending = ref [] in
    let manifest = ref [] in
    let skipped_failed = ref 0 in
    let skipped_uncached = ref 0 in
    List.iter groups ~f:(fun group ->
      let { checksum_str; releases; _ } = group in
      match find_cached corpus ~checksum_str with
      | Some dir_name ->
        ready := dir_name :: !ready;
        manifest := (dir_name, releases) :: !manifest
      | None when no_sync -> skipped_uncached := !skipped_uncached + List.length releases
      | None ->
        let prev_error =
          if retry_failed
          then None
          else Io.read_file (Path.relative failed_dir checksum_str) |> Result.to_option
        in
        (match prev_error with
         | Some reason ->
           List.iter releases ~f:(fun { name; _ } -> report_gap gaps name reason);
           skipped_failed := !skipped_failed + List.length releases
         | None -> pending := group :: !pending));
    let ready = List.rev !ready in
    let pending = List.rev !pending in
    let scanned = ref (total - List.length pending) in
    let failed = ref 0 in
    let search_status = ref 1 in
    let search dir_names ~jobs =
      match query with
      | None -> Fiber.return ()
      | Some (rg, args) ->
        let throttle = Fiber.Throttle.create jobs in
        Fiber.parallel_iter (batches dir_names ~size:search_batch_size) ~f:(fun batch ->
          Fiber.Throttle.run throttle ~size:1 ~f:(fun () ->
            let+ code = search_batch corpus ~rg ~args batch in
            match code with
            | 0 -> if !search_status = 1 then search_status := 0
            | 1 -> ()
            | _ -> search_status := 2))
    in
    let progress () =
      if
        Option.is_none query && !scanned <> 0 && (!scanned mod 100 = 0 || !scanned = total)
      then Printf.printf "Processed %d/%d archive groups\n%!" !scanned total
    in
    let sync_pending throttle =
      Fiber.parallel_iter pending ~f:(fun group ->
        Fiber.Throttle.run throttle ~size:1 ~f:(fun () ->
          let { checksum_str; releases; _ } = group in
          let* result =
            Fiber.collect_errors (fun () -> sync_group corpus ~official group)
          in
          let result =
            match result with
            | Ok result -> result
            | Error errors ->
              Error (List.map errors ~f:exception_message |> String.concat ~sep:"; ")
          in
          incr scanned;
          progress ();
          match result with
          | Ok dir_name ->
            manifest := (dir_name, releases) :: !manifest;
            search [ dir_name ] ~jobs:1
          | Error error ->
            Io.write_file_exn (Path.relative failed_dir checksum_str) error;
            failed := !failed + List.length releases;
            List.iter releases ~f:(fun { name; _ } -> report_gap gaps name error);
            Fiber.return ()))
    in
    progress ();
    let+ () =
      if jobs = 1
      then
        let* () = search ready ~jobs:1 in
        sync_pending (Fiber.Throttle.create 1)
      else (
        let cached_jobs = if List.is_empty pending then jobs else max 1 (jobs / 4) in
        let download_jobs =
          if Option.is_some query && List.is_non_empty ready
          then jobs - cached_jobs
          else jobs
        in
        let throttle = Fiber.Throttle.create download_jobs in
        Fiber.fork_and_join_unit
          (fun () ->
             let* () = search ready ~jobs:cached_jobs in
             Fiber.Throttle.resize throttle jobs)
          (fun () -> sync_pending throttle))
    in
    if Option.is_some gaps then write_manifest ~state !manifest;
    (match operation with
     | Sync ->
       Printf.printf "%d failed; Dune files: %s\n%!" !failed (Path.to_string output);
       if !failed = 0 then 0 else 1
     | Search _ ->
       if !skipped_failed > 0
       then
         Printf.eprintf
           "Skipped %d previously failed releases (run sync to retry); see %s\n%!"
           !skipped_failed
           (Path.relative state "gaps.tsv" |> Path.to_string);
       if !skipped_uncached > 0
       then
         Printf.eprintf "Skipped %d uncached releases (--no-sync)\n%!" !skipped_uncached;
       if !failed > 0
       then
         Printf.eprintf
           "%d releases could not be synced; see %s\n%!"
           !failed
           (Path.relative state "gaps.tsv" |> Path.to_string);
       if !failed > 0 then 2 else !search_status)
;;

let sibling_with_suffix path suffix =
  let str = Path.to_string path in
  let base = if String.equal str "." then Path.to_absolute_filename path else str in
  if String.equal base "/"
  then User_error.raise [ Pp.text "--output cannot be the filesystem root" ];
  Path.of_string_allow_outside_workspace (base ^ suffix)
;;

let corpus_path output includes =
  match includes with
  | [] -> output
  | _ :: _ ->
    let key =
      String.concat ~sep:"\x00" includes |> Dune_digest.string |> Dune_digest.to_string
    in
    Path.relative (sibling_with_suffix output ".profiles") key
;;

let run operation { output; repo; jobs; includes; packages } =
  if jobs < 1 then User_error.raise [ Pp.text "--jobs must be positive" ];
  Log.init No_log_file;
  Path.set_root (Path.External.cwd ());
  Path.Build.set_build_dir (Path.Outside_build_dir.of_string "_build");
  Clflags.display := Quiet;
  let includes = List.sort_uniq includes ~compare:String.compare in
  let include_globs = List.map includes ~f:(Dune_lang.Glob.of_string_exn Loc.none) in
  let package_globs = List.map packages ~f:(Dune_lang.Glob.of_string_exn Loc.none) in
  let output = corpus_path (Path.of_string_allow_outside_workspace output) includes in
  let state = sibling_with_suffix output ".state" in
  let corpus =
    { output
    ; state
    ; done_dir = Path.relative state "done"
    ; by_checksum = Path.relative state "by-checksum"
    ; failed_dir = Path.relative state "failed"
    ; include_globs
    }
  in
  let repo = Option.map repo ~f:Path.of_string_allow_outside_workspace in
  Path.mkdir_p output;
  Path.mkdir_p state;
  let config : Scheduler.Config.t =
    { concurrency = jobs; print_ctrl_c_warning = false; watch_exclusions = [] }
  in
  let no_sync =
    match operation with
    | Sync -> false
    | Search { no_sync; _ } -> no_sync
  in
  let lock = Path.relative state "lock" in
  let fd =
    Unix.openfile (Path.to_string lock) [ O_CREAT; O_WRONLY; O_CLOEXEC ] 0o600
    |> Fd.unsafe_of_unix_file_descr
  in
  let lock_kind = if no_sync then Flock.Shared else Flock.Exclusive in
  let run_with_gaps f =
    if (not no_sync) && List.is_empty package_globs
    then Io.with_file_out (Path.relative state "gaps.tsv") ~f:(fun gaps -> f (Some gaps))
    else f None
  in
  Exn.protect
    ~finally:(fun () -> Fd.close fd)
    ~f:(fun () ->
      match Flock.lock_non_block (Flock.create fd) lock_kind with
      | Error e -> Unix_error.Detailed.raise (e, "flock", Path.to_string lock)
      | Ok `Failure -> User_error.raise [ Pp.text "Another sync is using this corpus" ]
      | Ok `Success ->
        run_with_gaps (fun gaps ->
          Scheduler.Run.go config ~file_watcher:No_watcher (fun () ->
            run_operation operation corpus ~package_globs ~repo ~jobs gaps)))
;;

let command =
  let open Cmdliner in
  let open Term.Syntax in
  let options =
    let+ output =
      Arg.(
        value
        & opt string default_output
        & info [ "output" ] ~docv:"DIR" ~doc:"Cache directory.")
    and+ repo =
      Arg.(
        value
        & opt (some string) None
        & info
            [ "repo" ]
            ~docv:"DIR"
            ~doc:"Read metadata from a local opam repository instead of the public index.")
    and+ jobs =
      Arg.(value & opt int 16 & info [ "jobs" ] ~docv:"N" ~doc:"Maximum concurrent jobs.")
    and+ packages =
      Arg.(
        value
        & opt_all string []
        & info
            [ "package" ]
            ~docv:"GLOB"
            ~doc:"Only use packages whose names match one of these globs. Repeatable.")
    and+ includes =
      Arg.(
        value
        & opt_all string []
        & info
            [ "include" ]
            ~docv:"GLOB"
            ~doc:
              "Keep extra files whose basenames match GLOB. Repeatable. Each set of \
               globs has a separate cache.")
    in
    { output; repo; jobs; includes; packages }
  in
  let sync_command =
    let term =
      let+ options = options in
      run Sync options
    in
    let doc = "Sync the latest published release of each opam package." in
    Cmd.v (Cmd.info "sync" ~doc) term
  in
  let search_command =
    let term =
      let+ options = options
      and+ args = Arg.(non_empty & pos_all string [] & info [] ~docv:"RG-ARG")
      and+ refresh =
        Arg.(
          value
          & flag
          & info
              [ "refresh" ]
              ~doc:
                "Re-download the public opam index before searching instead of reusing \
                 the cached index.")
      and+ no_sync =
        Arg.(
          value
          & flag
          & info
              [ "no-sync" ]
              ~doc:"Search only already-cached releases without making network requests.")
      in
      run (Search { args; refresh; no_sync }) options
    in
    let doc = "Search each latest release archive with ripgrep as soon as it is ready." in
    let man =
      [ `S "DESCRIPTION"
      ; `P
          "Reuses the cached public opam index (pass --refresh to update it, or --repo \
           for a local checkout). Pass ripgrep options and patterns after --. Archive \
           directories are supplied as search paths; use --glob to narrow them. Shared \
           archives are stored and searched once under a representative release, with \
           the full mapping written to manifest.tsv. Cached archives are searched in \
           batches while missing archives download. Sorting and statistics apply to each \
           ripgrep invocation."
      ; `S "EXAMPLES"
      ; `Pre "opam-dune-search search -- -n -g dune 'inline_tests'"
      ; `Pre "opam-dune-search search --no-sync -- --files -g dune-project"
      ; `Pre "opam-dune-search search --include '*.opam' -- -g '*.opam' 'depends:'"
      ]
    in
    Cmd.v (Cmd.info "search" ~doc ~man) term
  in
  let doc = "Search the latest opam releases' Dune files with ripgrep." in
  Cmd.group (Cmd.info "opam-dune-search" ~doc) [ sync_command; search_command ]
;;

let () =
  try exit (Cmdliner.Cmd.eval' ~catch:false command) with
  | Dune_scheduler.Shutdown.E (Signal signal) -> exit (128 + Signal.to_int signal)
  | exn ->
    Dune_util.Report_error.report (Exn_with_backtrace.capture exn);
    exit 2
;;
