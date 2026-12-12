open Import
module Lock_dir = Dune_pkg.Lock_dir
module Solver_env = Dune_pkg.Solver_env
module Package_variable_name = Dune_lang.Package_variable_name
module Variable_value = Dune_pkg.Variable_value

let poll_solver_env_from_current_system () =
  Dune_pkg.Sys_poll.make ~path:(Env_path.path Stdune.Env.initial)
  |> Dune_pkg.Sys_poll.solver_env_from_current_system
;;

let get_lock_dir_and_dune_version ~lock_dir_path =
  Memo.run
  @@
  let open Memo.O in
  let+ workspace = Workspace.workspace ()
  and+ dune_version = Source_tree.root_dune_version () in
  Workspace.find_lock_dir workspace lock_dir_path, dune_version
;;

let solver_env_from_system_and_context ~lock_dir_path =
  let open Fiber.O in
  let+ current_system = poll_solver_env_from_current_system () >>| Option.some
  and+ lock_dir, dune_version = get_lock_dir_and_dune_version ~lock_dir_path in
  Workspace.Lock_dir.combined_solver_env lock_dir ~dune_version ~current_system
  |> Solver_env.variables
;;

module Version_preference = struct
  include Dune_pkg.Version_preference

  let term =
    let all_strings = List.map all_by_string ~f:fst in
    let doc =
      sprintf
        "Whether to prefer the newest compatible version of a package or the oldest \
         compatible version of packages while solving dependencies. This overrides any \
         setting in the current workspace. The default is %s."
        (to_string default)
    in
    let docv = String.concat ~sep:"|" all_strings |> sprintf "(%s)" in
    Arg.(
      value
      & opt (some (enum all_by_string)) None
      & info [ "version-preference" ] ~doc:(Some doc) ~docv)
  ;;

  let choose ~from_arg ~from_context =
    match from_arg, from_context with
    | Some from_arg, _ -> from_arg
    | None, Some from_context -> from_context
    | None, None -> default
  ;;
end

let repositories_of_workspace (workspace : Workspace.t) =
  List.map workspace.repos ~f:(fun repo ->
    Dune_pkg.Pkg_workspace.Repository.name repo, repo)
  |> Dune_pkg.Pkg_workspace.Repository.Name.Map.of_list_exn
;;

let repositories_of_lock_dir workspace ~lock_dir_path =
  (Workspace.lock_dir workspace lock_dir_path).repositories
;;

let find_local_packages =
  let open Memo.O in
  Dune_rules.Dune_load.packages ()
  >>| Package.Name.Map.map ~f:Dune_pkg.Local_package.of_package
;;

let pp_package { Lock_dir.Pkg.info = { Lock_dir.Pkg_info.name; version; avoid; _ }; _ } =
  let warn =
    if avoid
    then Pp.tag User_message.Style.Warning (Pp.text " (this version should be avoided)")
    else Pp.nop
  in
  let open Pp.O in
  Pp.verbatim
    (Package_name.to_string name ^ "." ^ Dune_pkg.Package_version.to_string version)
  ++ warn
;;

let pp_packages packages = Pp.enumerate packages ~f:pp_package

module Lock_dirs_arg = struct
  type t =
    | All
    | Selected of Path.Source.t list

  let term =
    let+ builder = Common.Builder.term
    and+ lock_dirs =
      Common.one_of
        (let+ arg =
           Arg.(
             value
             & pos_all string []
             & info
                 []
                 ~docv:"LOCKDIRS"
                 ~doc:
                   (Some
                      "Lock directories to check for outdated packages. Defaults to \
                       dune.lock."))
         in
         fun root -> Selected (List.map arg ~f:(Workspace_root.source_path root)))
        (let+ _all =
           Arg.(
             value
             & flag
             & info
                 [ "all" ]
                 ~doc:
                   (Some
                      "Check all lock directories in the workspace for outdated packages."))
         in
         fun _ -> All)
    in
    let common, config = Common.init (Common.Builder.forbid_builds builder) in
    config, lock_dirs (Common.root common)
  ;;

  let lock_dirs_of_workspace t (workspace : Workspace.t) =
    let module Set = Path.Source.Set in
    let default_path = Dune_rules.Lock_dir.default_source_path in
    let workspace_lock_dirs =
      default_path
      :: List.map workspace.lock_dirs ~f:(fun (lock_dir : Workspace.Lock_dir.t) ->
        lock_dir.path)
      |> Set.of_list
      |> Set.to_list
    in
    match t with
    | All -> workspace_lock_dirs
    | Selected [] -> [ default_path ]
    | Selected chosen_lock_dirs ->
      let workspace_lock_dirs_set = Set.of_list workspace_lock_dirs in
      let chosen_lock_dirs_set = Set.of_list chosen_lock_dirs in
      if Set.is_subset chosen_lock_dirs_set ~of_:workspace_lock_dirs_set
      then chosen_lock_dirs
      else (
        let unknown_lock_dirs =
          Set.diff chosen_lock_dirs_set workspace_lock_dirs_set |> Set.to_list
        in
        let f x = Path.pp (Path.source x) in
        User_error.raise
          [ Pp.text
              "The following directories are not lock directories in this workspace:"
          ; Pp.enumerate unknown_lock_dirs ~f
          ; Pp.text "This workspace contains the following lock directories:"
          ; Pp.enumerate workspace_lock_dirs ~f
          ])
  ;;

  let read_lock_dirs t ~local_packages =
    let open Memo.O in
    let+ workspace = Workspace.workspace () in
    lock_dirs_of_workspace t workspace
    |> List.filter_map ~f:(fun lock_dir_path ->
      if Fpath.exists (Path.Source.to_string lock_dir_path)
      then (
        let path = Path.source lock_dir_path in
        let res =
          match
            let lock_dir = Dune_pkg.Lock_dir.read_disk_unchecked path in
            Dune_pkg.Lock_dir.check_dependencies
              lock_dir
              ~lock_dir_path:path
              ~local_packages
            |> User_error.ok_exn;
            lock_dir
          with
          | lock_dir -> Ok lock_dir
          | exception User_error.E e -> Error e
        in
        Some (lock_dir_path, res))
      else None)
  ;;
end

let error_if_pkg_management_disabled (workspace : Workspace.t) =
  match workspace.config.pkg_enabled with
  | Set (_, `Enabled) | Unset -> ()
  | Set (Cli, `Disabled) ->
    User_error.raise
      [ Pp.text "Package management is disabled in a command line argument." ]
      ~hints:
        [ Pp.text
            "To enable package management, remove the explicit --pkg=disabled flag from \
             your command line arguments."
        ]
  | Set (Loc loc, `Disabled) ->
    User_error.raise
      ~loc
      [ Pp.text "Package management is disabled in workspace configuration." ]
      ~hints:
        [ Pp.text
            "To enable package management, remove the explicit (pkg disabled) setting \
             from your dune-workspace file."
        ]
;;

let error_if_pkg_management_not_enabled workspace =
  error_if_pkg_management_disabled workspace;
  if not (Workspace.pkg_enabled workspace)
  then
    User_error.raise
      [ Pp.text "Package management is not enabled in this project." ]
      ~hints:
        [ Pp.concat
            ~sep:Pp.space
            [ Pp.text "Create a lock directory with"
            ; User_message.command "dune pkg lock"
            ; Pp.text "or add (pkg enabled) to your dune-workspace file."
            ]
        ]
;;
