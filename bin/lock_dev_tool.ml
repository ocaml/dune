open Import
module Lock_dir = Dune_pkg.Lock_dir
module Pin = Dune_pkg.Pin

let is_enabled =
  lazy
    (match Config.get Dune_rules.Compile_time.lock_dev_tools with
     | `Enabled -> true
     | `Disabled -> false)
;;

(* Returns a version constraint accepting (almost) all versions whose prefix is
   the given version. This allows alternative distributions of packages to be
   chosen, such as choosing "ocamlformat.0.26.2+binary" when .ocamlformat
   contains "version=0.26.2". *)
let relaxed_version_constraint_of_version version =
  let open Dune_lang in
  let min_version = Package_version.to_string version in
  (* The goal here is to add a suffix to [min_version] to construct a version
     number higher than than any version number likely to appear with
     [min_version] as a prefix. "_" is the highest ascii symbol that can appear
     in version numbers, excluding "~" which has a special meaning. It's
     conceivable that one or two consecutive "_" characters may be used in a
     version, so this appends "___" to [min_version].

     Read more at: https://opam.ocaml.org/doc/Manual.html#Version-ordering
  *)
  let max_version = min_version ^ "___MAX_VERSION" in
  Package_constraint.And
    [ Package_constraint.Uop
        (Relop.Gte, Package_constraint.Value.String_literal min_version)
    ; Package_constraint.Uop
        (Relop.Lte, Package_constraint.Value.String_literal max_version)
    ]
;;

(* The solver satisfies dependencies for local packages, but tools are not
   local packages. As a workaround, create an empty local package which
   depends on the tool packages. *)
let make_local_package_wrapping_tools ~name ~dependencies : Dune_pkg.Local_package.t =
  { Dune_pkg.Local_package.name = Package_name.of_string name
  ; version = Dune_pkg.Lock_dir.Pkg_info.default_version
  ; dependencies = Dune_pkg.Dependency_formula.of_dependencies dependencies
  ; conflicts = []
  ; depopts = []
  ; pins = Package_name.Map.empty
  ; conflict_class = []
  ; loc = Loc.none
  ; command_source = Opam_file { build = []; install = [] }
  }
;;

(* Collect all pins from all projects and filter to only compiler packages.
   This allows dev tools to use the same pinned compiler as the main project. *)
let compiler_pins = Memo.O.(Pkg.Lock.project_pins >>| Pin.DB.filter_compilers)

(* Solve [local_package] into the lock dir of the tool [name], as [request]
   says. *)
let solve_request ~name ~(request : Pkg.Lock.lock_dir_request) ~project_pins ~local_package =
  let open Memo.O in
  let* solver_env_from_current_system =
    Pkg.Pkg_common.poll_solver_env_from_current_system () |> Memo.of_reproducible_fiber
  and* workspace = Workspace.workspace ()
  and* dune_version = Source_tree.root_dune_version () in
  let local_packages =
    Package_name.Map.singleton local_package.Dune_pkg.Local_package.name local_package
  in
  let+ () =
    Memo.of_reproducible_fiber
    @@ Pkg.Lock.solve
         workspace
         ~dune_version
         ~local_packages
         ~project_pins
         ~solver_env_from_current_system
         ~version_preference:None
         ~lock_dirs:[ request ]
         ~print_perf_stats:false
         ~portable_lock_dir:false
  in
  Dune_engine.Fs_memo.invalidate_cache
    (External (Dune_rules.Lock_dir.tool_external_lock_dir name))
;;

(* Solve the tool [name] into its lock dir, solving [local_package] with the
   settings of [lock_dir_config]. *)
let solve ~name ~(lock_dir_config : Workspace.Lock_dir.t) ~project_pins ~local_package =
  let path =
    Dune_rules.Lock_dir.tool_external_lock_dir name
    |> Dune_pkg.Pkg_workspace.dev_tool_path_to_source_dir
  in
  solve_request
    ~name
    ~request:
      { Pkg.Lock.lock_dir = { lock_dir_config with path }
      ; provided = Package_name.Map.empty
      ; parent = Package_name.Map.empty
      }
    ~project_pins
    ~local_package
;;

(* Some dev tools must be built with the same version of the ocaml compiler as
   the project. This function returns the compiler package used to compile the
   project in the default build context. *)

let compiler_package () =
  let open Memo.O in
  let context = Context_name.default in
  let* result = Dune_rules.Lock_dir.get context
  and* platform = Dune_rules.Lock_dir.Sys_vars.solver_env in
  match result with
  | Error _ ->
    User_error.raise
      [ Pp.text "Unable to load the lockdir for the default build context." ]
      ~hints:
        [ Pp.concat
            ~sep:Pp.space
            [ Pp.text "Try running"; User_message.command "dune build" ]
        ]
  | Ok lockfile ->
    let pkgs = Lock_dir.Packages.pkgs_on_platform_by_name lockfile.packages ~platform in
    (match lockfile.ocaml with
     | None ->
       User_error.raise
         [ Pp.textf "No compiler declared in the lockfile" ]
         ~hints:
           [ Pp.concat
               ~sep:Pp.space
               [ Pp.text
                   "Add a dependency on a compiler to one of the packages in \
                    dune-project and then run"
               ; User_message.command "dune build"
               ]
           ]
     | Some (_loc, pkg_name) ->
       (match Package_name.Map.find pkgs pkg_name with
        | None ->
          User_error.raise
            [ Pp.textf "Compiler package %s not found." (Package_name.to_string pkg_name)
            ]
        | Some pkg -> Memo.return pkg))
;;

let compiler_constraints () =
  let open Memo.O in
  let open Dune_lang in
  let+ pkg = compiler_package () in
  let version = pkg.info.version in
  let constraint_ =
    Some (Package_constraint.Uop (Eq, String_literal (Package_version.to_string version)))
  in
  [ { Package_dependency.name = pkg.info.name; constraint_ } ]
;;

let extra_dependencies dev_tool =
  match Dune_pkg.Dev_tool.needs_to_build_with_same_compiler_as_project dev_tool with
  | false -> Memo.return []
  | true -> compiler_constraints ()
;;

let lockdir_status dev_tool =
  let open Memo.O in
  let dev_tool_lock_dir = Dune_rules.Lock_dir.dev_tool_external_lock_dir dev_tool in
  let* lock_dir_exists =
    Dune_engine.Fs_memo.dir_exists (Path.Outside_build_dir.External dev_tool_lock_dir)
  in
  match lock_dir_exists with
  | false -> Memo.return `No_lockdir
  | true ->
    let dev_tool_lock_dir = Path.external_ dev_tool_lock_dir in
    (match Lock_dir.read_disk dev_tool_lock_dir with
     | Error _ -> Memo.return `No_lockdir
     | Ok { packages; _ } ->
       let* platform =
         Pkg.Pkg_common.poll_solver_env_from_current_system ()
         |> Memo.of_reproducible_fiber
       in
       let packages = Lock_dir.Packages.pkgs_on_platform_by_name packages ~platform in
       let package_name = Dune_pkg.Dev_tool.package_name dev_tool in
       (match Package_name.Map.find packages package_name with
        | None ->
          Memo.return
            (`Lockdir_missing_entry_for_tool
                (User_message.make
                   [ Pp.textf
                       "The lock directory for the tool %S exists but does not contain a \
                        lockfile for the package %S. This may indicate that the lock \
                        directory has been tampered with. Please avoid making manual \
                        changes to tool lock directories. The tool will now be relocked."
                       (Dune_pkg.Dev_tool.exe_name dev_tool)
                       (Package_name.to_string package_name)
                   ]))
        | Some pkg ->
          (match
             Dune_pkg.Dev_tool.needs_to_build_with_same_compiler_as_project dev_tool
           with
           | false -> Memo.return (`Lockdir_ok_with_tool_pkg pkg)
           | true ->
             let open Memo.O in
             let* compiler = compiler_package () in
             (match Package_name.Map.find packages compiler.info.name with
              | None -> Memo.return `No_compiler_lockfile_in_lockdir
              | Some pkg ->
                let+ ocaml_compiler = compiler_package () in
                (match Lock_dir.Pkg.equal pkg ocaml_compiler with
                 | true -> `Lockdir_ok_with_tool_pkg pkg
                 | false ->
                   `Dev_tool_needs_to_be_relocked_because_project_compiler_version_changed
                     (User_message.make
                        [ Pp.textf
                            "The version of the compiler package (%S) in this project's \
                             lockdir has changed to %s (formerly the compiler version \
                             was %s). The dev-tool %S will be re-locked and rebuilt with \
                             this version of the compiler."
                            (Package_name.to_string compiler.info.name)
                            (Package_version.to_string ocaml_compiler.info.version)
                            (Package_version.to_string pkg.info.version)
                            (Dune_pkg.Dev_tool.package_name dev_tool
                             |> Package_name.to_string)
                        ]))))))
;;

(* [lock_dev_tool_at_version dev_tool version] generates the lockdir for the
   dev tool [dev_tool]. If [version] is [Some v] then version [v] of the tool
   will be chosen by the solver. Otherwise the solver is free to choose the
   appropriate version of the tool to install. *)
let lock_dev_tool_at_version dev_tool version =
  let open Memo.O in
  let* need_to_solve =
    lockdir_status dev_tool
    >>| function
    | `Lockdir_ok_with_tool_pkg (pkg : Dune_pkg.Lock_dir.Pkg.t) ->
      (match version with
       | None -> false
       | Some version ->
         (* If this function was passed a specific version, and the dev
            tool's lockfile contains a different version from the specified
            version, regenerate the lockdir. *)
         let different_version_currently_locked =
           not (Package_version.equal pkg.info.version version)
         in
         if different_version_currently_locked
         then
           Console.print
             [ Pp.textf
                 "The lock directory for the tool %S exists but contains a solution for \
                  %s of the tool, whereas version %s now needs to be installed. The tool \
                  will now be re-locked."
                 (Dune_pkg.Dev_tool.exe_name dev_tool)
                 (Package_version.to_string pkg.info.version)
                 (Package_version.to_string version)
             ];
         different_version_currently_locked)
    | `No_lockdir -> true
    | `No_compiler_lockfile_in_lockdir ->
      Console.print
        [ Pp.textf
            "The lockdir for %s lacks a lockfile for %s. Regenerating..."
            (Dune_pkg.Dev_tool.package_name dev_tool |> Package_name.to_string)
            "ocaml"
        ];
      true
    | `Dev_tool_needs_to_be_relocked_because_project_compiler_version_changed message ->
      Console.print_user_message message;
      true
    | `Lockdir_missing_entry_for_tool message ->
      User_warning.emit_message message;
      true
  in
  if need_to_solve
  then
    let* extra_dependencies = extra_dependencies dev_tool
    and* workspace = Workspace.workspace ()
    and* compiler_pins = compiler_pins in
    let name = Dune_pkg.Dev_tool.tool_name dev_tool in
    let local_package =
      let dependency =
        { Dune_lang.Package_dependency.name = Dune_pkg.Dev_tool.package_name dev_tool
        ; constraint_ = Option.map version ~f:relaxed_version_constraint_of_version
        }
      in
      make_local_package_wrapping_tools
        ~name:(Dune_pkg.Tool_name.to_string name ^ "_dev_tool_wrapper")
        ~dependencies:(dependency :: extra_dependencies)
    in
    let lock_dir_config =
      Dune_rules.Lock_dir.tool_external_lock_dir name
      |> Path.external_
      |> Workspace.lock_dir workspace
    in
    solve ~name ~lock_dir_config ~project_pins:compiler_pins ~local_package
  else Memo.return ()
;;

let lock_ocamlformat () =
  let version = Dune_pkg.Ocamlformat.version_of_current_project's_ocamlformat_config () in
  lock_dev_tool_at_version Ocamlformat version
;;

(* A package taken from the parent context, in the form the solver accepts:
   its name, its version and its dependencies. *)
let local_package_of_shared_pkg ~platform ~conflict_class (pkg : Lock_dir.Pkg.t) =
  let dependencies =
    Lock_dir.Conditional_choice.choose_for_platform pkg.depends ~platform
    |> Option.value ~default:[]
    |> List.map ~f:(fun { Lock_dir.Dependency.name; loc = _ } ->
      { Dune_lang.Package_dependency.name; constraint_ = None })
    |> Dune_pkg.Dependency_formula.of_dependencies
  in
  { Dune_pkg.Local_package.name = pkg.info.name
  ; version = pkg.info.version
  ; dependencies
  ; conflicts = []
  ; conflict_class
  ; depopts = []
  ; pins = Package_name.Map.empty
  ; loc = Loc.none
  ; command_source = Dune_pkg.Local_package.Opam_file { build = []; install = [] }
  }
;;

let resolved_package_of_shared_pkg ~platform ~conflict_class (pkg : Lock_dir.Pkg.t) =
  let local_package = local_package_of_shared_pkg ~platform ~conflict_class pkg in
  let opam_file =
    Dune_pkg.Local_package.for_solver local_package
    |> Dune_pkg.Local_package.For_solver.to_opam_file
  in
  let opam_package =
    OpamPackage.create
      (Dune_pkg.Package_name.to_opam_package_name pkg.info.name)
      (Dune_pkg.Package_version.to_opam_package_version pkg.info.version)
  in
  Dune_pkg.Resolved_package.local_package
    ~command_source:local_package.command_source
    (Loc.none, opam_file)
    opam_package
;;

(* What the solver needs to lock a tool group that inherits [context]: the
   lock directory to write, the packages forced from the context, all the
   packages of the context, and the pins of the project. *)
let inherit_lock_request (group : Workspace.Tool_group.t) ~context ~shared_packages =
  let open Memo.O in
  let+ workspace = Workspace.workspace ()
  and+ parent = Dune_rules.Lock_dir.parent_lock_dir group ~context
  and+ platform = Dune_rules.Lock_dir.Sys_vars.solver_env
  and+ parent_path = Dune_rules.Lock_dir.get_path context
  and+ project_pins = Pkg.Lock.project_pins in
  let parent_path =
    match parent_path with
    | Some path -> path
    | None ->
      Code_error.raise
        "inherited context has no lock dir path"
        [ "context", Context_name.to_dyn context ]
  in
  let parent_packages = Lock_dir.packages_on_platform parent ~platform in
  (* The compiler and the shared packages, with everything they depend on,
     are forced from the context. *)
  let hard_roots =
    let explicit =
      Option.value shared_packages ~default:[]
      |> List.map ~f:snd
      |> Package_name.Set.of_list
    in
    match parent.ocaml with
    | None -> explicit
    | Some (_, ocaml) -> Package_name.Set.add explicit ocaml
  in
  let hard =
    match Lock_dir.transitive_dependency_closure parent ~platform hard_roots with
    | Ok hard -> hard
    | Error (`Missing_packages packages) ->
      User_error.raise
        ~loc:group.loc
        [ Pp.textf
            "The following shared packages are not in the lock directory of \
             context %S: %s"
            (Context_name.to_string context)
            (Package_name.Set.to_list packages
             |> List.map ~f:Package_name.to_string
             |> String.concat ~sep:", ")
        ]
  in
  let provided =
    Package_name.Map.filteri parent_packages ~f:(fun name _ ->
      Package_name.Set.mem hard name)
    |> Package_name.Map.mapi ~f:(fun name pkg ->
      (* The parent's lock does not record conflicts. We know one: its
         compiler cannot be installed next to another compiler. *)
      let conflict_class =
        match parent.ocaml with
        | Some (_, compiler) when Package_name.equal compiler name ->
          [ Package_name.of_string "ocaml-core-compiler" ]
        | _ -> []
      in
      resolved_package_of_shared_pkg ~platform ~conflict_class pkg)
  in
  let path =
    Dune_rules.Lock_dir.tool_external_lock_dir (Workspace.Tool_group.name group)
    |> Dune_pkg.Pkg_workspace.dev_tool_path_to_source_dir
  in
  let lock_dir = { (Workspace.lock_dir workspace parent_path) with path } in
  { Pkg.Lock.lock_dir; provided; parent = parent_packages }, project_pins
;;

let lock_tool_group (group : Workspace.Tool_group.t) =
  let open Memo.O in
  let name = Workspace.Tool_group.name group in
  let* local_package = Dune_rules.Lock_dir.tool_group_package group in
  match group.lock_dir with
  | Lock_dir lock_dir_config ->
    solve ~name ~lock_dir_config ~project_pins:Pin.DB.empty ~local_package
  | Inherit { context = _, context; shared_packages } ->
    let* request, project_pins =
      inherit_lock_request group ~context ~shared_packages
    in
    solve_request ~name ~request ~project_pins ~local_package
;;

(* A tool group named after a builtin dev tool replaces it. Like the builtin,
   it is only locked when its lock dir is missing or out of sync. *)
let lock_dev_tool dev_tool =
  let open Memo.O in
  let name = Dune_pkg.Dev_tool.tool_name dev_tool in
  let* workspace = Workspace.workspace () in
  match
    List.find workspace.tool_groups ~f:(fun group ->
      Dune_pkg.Tool_name.equal (Workspace.Tool_group.name group) name)
  with
  | Some group ->
    let lock_dir = Dune_rules.Lock_dir.tool_external_lock_dir name in
    let* up_to_date =
      Dune_engine.Fs_memo.dir_exists (Path.Outside_build_dir.External lock_dir)
      >>= function
      | false -> Memo.return false
      | true ->
        (match Lock_dir.read_disk (Path.external_ lock_dir) with
         | Error _ -> Memo.return false
         | Ok lock_dir -> Dune_rules.Lock_dir.tool_group_up_to_date group lock_dir)
    in
    if up_to_date then Memo.return () else lock_tool_group group
  | None ->
    (match dev_tool with
     | Ocamlformat -> lock_ocamlformat ()
     | other -> lock_dev_tool_at_version other None)
;;
