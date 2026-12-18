open Import
open Memo.O
open Dune_pkg
include Dune_pkg.Lock_dir

module Sys_vars = struct
  type t =
    { os : string option Memo.Lazy.t
    ; os_version : string option Memo.Lazy.t
    ; os_distribution : string option Memo.Lazy.t
    ; os_family : string option Memo.Lazy.t
    ; arch : string option Memo.Lazy.t
    ; sys_ocaml_version : string option Memo.Lazy.t
    }

  let os t (v : Dune_lang.Pform.Var.Os.t) =
    Memo.Lazy.force
      (match v with
       | Os -> t.os
       | Os_version -> t.os_version
       | Os_distribution -> t.os_distribution
       | Os_family -> t.os_family)
  ;;

  let poll =
    let vars =
      lazy
        (let path = Env_path.path (Global.rule_env ()) in
         Sys_poll.make ~path)
    in
    let sys_poll_memo key =
      Memo.lazy_ ~name:"sys-poll-vars" ~cutoff:(Option.equal String.equal) (fun () ->
        let vars = Lazy.force vars in
        Memo.of_reproducible_fiber @@ key vars)
    in
    { os = sys_poll_memo Sys_poll.os
    ; os_version = sys_poll_memo Sys_poll.os_version
    ; os_distribution = sys_poll_memo Sys_poll.os_distribution
    ; os_family = sys_poll_memo Sys_poll.os_family
    ; arch = sys_poll_memo Sys_poll.arch
    ; sys_ocaml_version = sys_poll_memo Sys_poll.sys_ocaml_version
    }
  ;;

  let os_values t v =
    let+ v = os t v in
    [ Value.String (Option.value v ~default:"") ]
  ;;

  (* A pform expander for expanding a subset of the variables in "lang dune" (ie. the
     same variables available in dune files) based on the OPAM variables polled
     by this module. OPAM variables are converted to their equivalent dune
     values, for example "os = macos" will be converted to "system = macosx". *)
  let expand t ~(source : Dune_sexp.Template.Pform.t) (pform : Pform.t) =
    match pform with
    | Macro _ ->
      User_error.raise
        ~loc:source.loc
        [ Pp.text "Macros are not allowed in this position." ]
    | Var var ->
      (* Convert values into the corresponding values that would be returned by
         "ocamlc -config". We can't actually run "ocamlc -config" here because
         ocamlc might not be installed yet. *)
      (match var with
       | Architecture ->
         let+ arch = Memo.Lazy.force t.arch in
         (match arch with
          | Some "x86_64" -> Some "amd64"
          | other -> other)
       | System ->
         let+ os = Memo.Lazy.force t.os in
         (match os with
          | Some "macos" -> Some "macosx"
          | other -> other)
       | _ ->
         User_error.raise
           ~loc:source.loc
           [ Pp.textf
               "%s isn't allowed in this position."
               (Dune_sexp.Template.Pform.describe source)
           ])
  ;;

  let solver_env =
    Memo.Lazy.create ~name:"solver-env" (fun () ->
      let open Memo.O in
      List.combine
        Package_variable_name.
          [ os; os_version; os_distribution; os_family; arch; sys_ocaml_version ]
        (let { os; os_version; os_distribution; os_family; arch; sys_ocaml_version } =
           poll
         in
         [ os; os_version; os_distribution; os_family; arch; sys_ocaml_version ])
      |> Memo.List.filter_map ~f:(fun (var, value) ->
        Memo.Lazy.force value
        >>| Option.map ~f:(fun value -> var, Variable_value.string value))
      >>| List.fold_left ~init:Solver_env.Variables.empty ~f:(fun acc (var, value) ->
        Solver_env.Variables.set acc var value))
    |> Memo.Lazy.force
  ;;
end

module Load = Make_load (struct
    include Memo

    let readdir_with_kinds path =
      let+ contents =
        match Path.as_outside_build_dir path with
        | None -> return (Readdir.read_directory_with_kinds (Path.to_string path))
        | Some path ->
          Fs_memo.dir_contents path >>| Stdune.Result.map ~f:Fs_memo.Dir_contents.to_list
      in
      match contents with
      | Ok contents -> contents
      | Error _ ->
        (* CR-someday rgrinberg: add some proper message here *)
        User_error.raise [ Pp.text "" ]
    ;;

    let with_lexbuf_from_file path ~f =
      match Path.as_outside_build_dir path with
      | Some path -> Fs_memo.with_lexbuf_from_file path ~f
      | None -> Io.Untracked.with_lexbuf_from_file_exn path ~f |> return
    ;;
  end)

let select_lock_dir lock_dir_selection =
  let* workspace = Workspace.workspace () in
  let expander ~source pform =
    Sys_vars.expand Sys_vars.poll ~source pform
    >>| function
    | None ->
      User_error.raise
        ~loc:source.loc
        [ Pp.textf
            "Unable to compute value for variable %S"
            (Dune_sexp.Template.Pform.describe source)
        ]
    | Some variable_value -> [ Value.String variable_value ]
  in
  Workspace.Lock_dir_selection.eval lock_dir_selection ~dir:workspace.dir ~f:expander
;;

let context =
  let name = Context_name.of_string "_lock" in
  Build_context.create ~name
;;

let default_dir = "dune.lock"

(* location where generated project lock dirs are stored *)
let path_prefix =
  (* the lock dir is always stored in the default context *)
  let ctx_name = Context_name.default |> Context_name.to_string in
  Path.Build.L.relative Private_context.t.build_dir [ ctx_name; ".lock" ]
;;

let default_source_path = Path.Source.(relative root default_dir)

let tool_external_lock_dirs_root () =
  let external_root =
    Path.Build.root |> Path.build |> Path.to_absolute_filename |> Path.External.of_string
  in
  Path.External.relative external_root ".dev-tools.locks"
;;

let tool_external_lock_dir name =
  Path.External.relative
    (tool_external_lock_dirs_root ())
    (Dune_pkg.Tool_name.to_string name)
;;

let dev_tool_external_lock_dir dev_tool =
  tool_external_lock_dir (Dev_tool.tool_name dev_tool)
;;

let tool_names () =
  let+ workspace = Workspace.workspace () in
  List.map Dev_tool.all ~f:Dev_tool.tool_name
  @ List.map workspace.tool_groups ~f:Workspace.Tool_group.name
  |> Dune_pkg.Tool_name.Set.of_list
;;

let tool_group_locked group =
  tool_external_lock_dir (Workspace.Tool_group.name group)
  |> Path.external_
  |> Path.to_string
  |> Fpath.exists
;;

let tool_groups_of_context ctx =
  let+ workspace = Workspace.workspace () in
  List.filter workspace.tool_groups ~f:(fun (group : Workspace.Tool_group.t) ->
    match group.lock_dir with
    | Lock_dir _ -> true
    | Inherit { context = _, parent; shared_packages = _ } ->
      Context_name.equal parent ctx)
;;

let find_tool_group name =
  let+ workspace = Workspace.workspace () in
  match
    List.find workspace.tool_groups ~f:(fun group ->
      Tool_name.equal name (Workspace.Tool_group.name group))
  with
  | Some group -> group
  | None -> Code_error.raise "unknown tool group" [ "name", Tool_name.to_dyn name ]
;;

let lock_dir_of_source p =
  let local = Path.Source.to_local p in
  Path.Build.append_local path_prefix local |> Path.build
;;

let get_source_path_for_context ctx_name =
  let* workspace = Workspace.workspace () in
  match
    List.find_map workspace.contexts ~f:(fun ctx ->
      match Context_name.equal (Workspace.Context.name ctx) ctx_name with
      | false -> None
      | true -> Some ctx)
  with
  | None | Some (Default { lock_dir = None; _ }) -> Memo.return (Some default_source_path)
  | Some (Default { lock_dir = Some lock_dir_selection; _ }) ->
    let+ source_lock_dir = select_lock_dir lock_dir_selection in
    Some source_lock_dir
  | Some (Opam _) -> Memo.return None
;;

let get_path ctx_name =
  get_source_path_for_context ctx_name
  >>= function
  | None -> Memo.return None
  | Some source_path ->
    Fs_memo.dir_exists (Path.Outside_build_dir.In_source_dir source_path)
    >>| (function
     | true -> Some (Path.source source_path)
     | false -> Some (lock_dir_of_source source_path))
;;

let get_workspace_lock_dir ctx =
  let* workspace = Workspace.workspace () in
  let+ path = get_path ctx in
  let open Option.O in
  let* path = path in
  Workspace.find_lock_dir workspace path
;;

let get_with_path =
  let read_lockdir =
    Memo.exec
      (Memo.create
         ~human_readable_description:(fun p ->
           Pp.textf "read lock directory %s" (Path.to_string_maybe_quoted p)
           |> Option.some)
         "read-lock-dir"
         ~input:(module Path)
         (fun path ->
            let* () =
              match path with
              | In_build_dir _ -> Build_system.build_dir path
              | In_source_tree _ | External _ -> Memo.return ()
            in
            Load.load path))
  in
  Per_context.create_by_name ~name:"lock-dir-get" (fun ctx ->
    Memo.lazy_ ~name:"lock-dir-get" (fun () ->
      let* path =
        get_path ctx
        >>| function
        | Some p -> p
        | None ->
          Code_error.raise
            "No lock dir path for context available"
            [ "context", Context_name.to_dyn ctx ]
      in
      read_lockdir path
      >>= function
      | Error e -> Memo.return (Error e)
      | Ok lock_dir ->
        let+ workspace_lock_dir = get_workspace_lock_dir ctx
        and+ dune_version = Source_tree.root_dune_version () in
        Solver_stats.Expanded_variable_bindings.validate_against_solver_env
          lock_dir.expanded_solver_variable_bindings
          (Workspace.Lock_dir.combined_solver_env
             workspace_lock_dir
             ~dune_version
             ~current_system:None);
        Ok (path, lock_dir))
    |> Memo.Lazy.force)
  |> Staged.unstage
;;

let get ctx = get_with_path ctx >>| Result.map ~f:snd
let get_exn ctx = get ctx >>| User_error.ok_exn

let lock_dir_active ctx =
  let open Memo.O in
  let* { config = { Dune_config_file.Dune_config.pkg_enabled; _ }; _ } =
    Workspace.workspace ()
  in
  match pkg_enabled with
  | Set (_, `Enabled) -> Memo.return true
  | Set (_, `Disabled) -> Memo.return false
  | Unset ->
    get_source_path_for_context ctx
    >>= (function
     | None -> Memo.return false
     | Some source -> Source_tree.find_dir source >>| Option.is_some)
;;

let parent_lock_dir (group : Workspace.Tool_group.t) ~context =
  lock_dir_active context
  >>= function
  | true -> get_exn context (* parent dir is locked *)
  | false ->
    let name = Tool_name.to_string (Workspace.Tool_group.name group) in
    User_error.raise
      ~loc:group.loc
      ~hints:[ Pp.text "Run 'dune pkg lock', or add (pkg enabled) to dune-workspace" ]
      [ Pp.textf
          "Tool group %S inherits context %S, which does not use package management"
          name
          (Context_name.to_string context)
      ]
;;

(* A tool group inheriting [context] is built with the exact compiler of
   [context], and with its [shared_packages]: it depends on the versions locked
   by [context] of these packages and of everything they depend on. *)
let inherited_dependencies (group : Workspace.Tool_group.t) ~context ~shared_packages =
  let+ lock_dir = parent_lock_dir group ~context
  and+ platform = Sys_vars.solver_env in
  let roots =
    let shared = List.map shared_packages ~f:snd in
    match lock_dir.ocaml with
    | None -> shared
    | Some (_, compiler) -> compiler :: shared
  in
  match
    transitive_dependency_closure lock_dir ~platform (Package_name.Set.of_list roots)
  with
  | Error (`Missing_packages missing) ->
    User_error.raise
      ~loc:group.loc
      [ Pp.textf
          "The following shared packages are not in the lock directory of context %S: %s"
          (Context_name.to_string context)
          (Package_name.Set.to_list missing
           |> List.map ~f:Package_name.to_string
           |> String.concat ~sep:", ")
      ]
  | Ok closure ->
    let packages = packages_on_platform lock_dir ~platform in
    Package_name.Set.to_list closure
    |> List.filter_map ~f:(fun name ->
      Package_name.Map.find packages name
      |> Option.map ~f:(fun (pkg : Pkg.t) ->
        { Dune_lang.Package_dependency.name
        ; constraint_ =
            Some (Uop (Eq, String_literal (Package_version.to_string pkg.info.version)))
        }))
;;

let tool_group_package (group : Workspace.Tool_group.t) =
  let+ inherited =
    match group.lock_dir with
    | Lock_dir _ -> Memo.return []
    | Inherit { context = _, context; shared_packages } ->
      inherited_dependencies
        group
        ~context
        ~shared_packages:(Option.value shared_packages ~default:[])
  in
  { Local_package.name =
      Package_name.of_string
        (Tool_name.to_string (Workspace.Tool_group.name group) ^ "_tool_group")
  ; version = Pkg_info.default_version
  ; dependencies =
      Dependency_formula.of_dependencies (inherited @ List.map group.tools ~f:snd)
  ; conflicts = []
  ; depopts = []
  ; pins = Package_name.Map.empty
  ; conflict_class = []
  ; loc = group.loc
  ; command_source = Opam_file { build = []; install = [] }
  }
;;

let tool_group_up_to_date group (lock_dir : t) =
  let+ package = tool_group_package group in
  let package =
    match lock_dir.parent_hash with
    | None -> package
    | Some _ ->
      (* A lock directory written by [dune tools lock] for an inheriting group
         is solved from the tools alone. Changes to the context's packages are
         detected with [parent_hash]. *)
      { package with
        dependencies = Dependency_formula.of_dependencies (List.map group.tools ~f:snd)
      }
  in
  match
    Package_universe.up_to_date
      (Package_name.Map.singleton package.name package)
      ~dependency_hash:(Option.map ~f:snd lock_dir.dependency_hash)
  with
  | `Valid -> true
  | `Invalid -> false
;;

let of_tool name =
  let* lock_dir = Load.load_exn (tool_external_lock_dir name |> Path.external_)
  and* workspace = Workspace.workspace () in
  match
    List.find workspace.tool_groups ~f:(fun group ->
      Tool_name.equal (Workspace.Tool_group.name group) name)
  with
  | None -> Memo.return lock_dir
  | Some group ->
    tool_group_up_to_date group lock_dir
    >>| (function
     | true -> lock_dir
     | false ->
       let name = Tool_name.to_string name in
       User_error.raise
         ~loc:group.loc
         ~hints:[ Pp.textf "run dune tools install %s" name ]
         [ Pp.textf "The lock dir is not in sync with the tool group %S" name ])
;;

let tool_group_tools (group : Workspace.Tool_group.t) =
  let+ lock_dir = of_tool (Workspace.Tool_group.name group)
  and+ package = tool_group_package group
  and+ platform = Sys_vars.solver_env in
  let selected =
    Package_universe.selected_dependencies_of_local_package
      (Package_universe.create_unvalidated
         ~platform
         (Package_name.Map.singleton package.name package)
         lock_dir)
      package.name
  in
  List.filter_map group.tools ~f:(fun (_, { Dune_lang.Package_dependency.name; _ }) ->
    Option.some_if (List.mem selected name ~equal:Package_name.equal) name)
;;

let load_tool_group group =
  Load.load_exn
    (tool_external_lock_dir (Workspace.Tool_group.name group) |> Path.external_)
;;

let tool_group_status (group : Workspace.Tool_group.t) =
  match tool_group_locked group with
  | false -> Memo.return `Unlocked
  | true ->
    let* lock_dir = load_tool_group group in
    (match group.lock_dir with
     | Lock_dir _ -> Memo.return (`Valid lock_dir)
     | Inherit { context = _, parent_ctx; shared_packages = _ } ->
       let+ parent = parent_lock_dir group ~context:parent_ctx
       and+ platform = Sys_vars.solver_env in
       let parent = packages_on_platform parent ~platform in
       (match up_to_date lock_dir ~parent with
        | `Valid -> `Valid lock_dir
        | `Stale -> `Stale parent_ctx))
;;

(* Get the tool group's lock dir *)
let of_tool_group (group : Workspace.Tool_group.t) =
  let name = Tool_name.to_string (Workspace.Tool_group.name group) in
  tool_group_status group
  >>| function
  | `Valid lock_dir -> lock_dir
  | `Unlocked ->
    User_error.raise
      ~loc:group.loc
      [ Pp.textf "Tool group %S is not locked." name ]
      ~hints:[ Pp.textf "Run 'dune tools lock %s'" name ]
  | `Stale parent_ctx ->
    User_error.raise
      ~loc:group.loc
      [ Pp.textf
          "The lock directory of tool group %S is out of date: the packages of context \
           %S have changed since it was locked."
          name
          (Context_name.to_string parent_ctx)
      ]
      ~hints:[ Pp.textf "Run 'dune tools lock %s'" name ]
;;

let lock_dirs_of_workspace (workspace : Workspace.t) =
  let module Set = Path.Source.Set in
  let+ lock_dirs_from_ctx =
    Memo.List.map workspace.contexts ~f:(function
      | Opam _ | Default { lock_dir = None; _ } -> Memo.return None
      | Default { lock_dir = Some selection; _ } ->
        let+ path = select_lock_dir selection in
        Some path)
    >>| List.filter_opt
  in
  match lock_dirs_from_ctx, workspace.lock_dirs with
  | [], [] -> Set.singleton default_source_path
  | lock_dirs_from_ctx, lock_dirs_from_toplevel ->
    let lock_paths_from_toplevel =
      List.map lock_dirs_from_toplevel ~f:(fun (lock_dir : Workspace.Lock_dir.t) ->
        lock_dir.path)
    in
    Set.union (Set.of_list lock_paths_from_toplevel) (Set.of_list lock_dirs_from_ctx)
;;

let source_kind (source : Dune_pkg.Source.t) =
  let loc, url = source.url in
  let error paragraphs = Error (User_error.make ~loc paragraphs) in
  if OpamUrl.is_local url && url.backend = `rsync
  then (
    let path =
      match Path.of_string_allow_outside_workspace url.path with
      | External e -> Ok (Path.Outside_build_dir.External e)
      | In_source_tree s -> Ok (Path.Outside_build_dir.In_source_dir s)
      | In_build_dir b ->
        error
          [ Pp.textf
              "package source path %s is inside the build directory"
              (Path.Build.to_string_maybe_quoted b)
          ]
    in
    match path with
    | Error _ as error -> Memo.return error
    | Ok path ->
      Fs_memo.path_kind path
      >>| (function
       | Error (ENOENT, _, _) ->
         error
           [ Pp.textf
               "%s does not exist"
               (Path.Outside_build_dir.to_string_maybe_quoted path)
           ]
       | Error exn ->
         error
           [ Pp.textf
               "unable to read %s"
               (Path.Outside_build_dir.to_string_maybe_quoted path)
           ; Unix_error.Detailed.pp exn
           ]
       | Ok S_REG -> Ok (`Local (`File, path))
       | Ok S_DIR ->
         let path =
           match source.subpath with
           | None -> path
           | Some subpath -> Path.Outside_build_dir.append_local path subpath
         in
         Ok (`Local (`Directory, path))
       | Ok _kind ->
         error
           [ Pp.textf
               "path %s is not a directory or a file"
               (Path.Outside_build_dir.to_string_maybe_quoted path)
           ]))
  else Memo.return (Ok `Fetch)
;;
