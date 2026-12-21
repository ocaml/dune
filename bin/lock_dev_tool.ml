open Import
module Lock_dir = Dune_pkg.Lock_dir
module Pin = Dune_pkg.Pin

(* Solve the tool [name] into its lock dir, solving [local_package] with the
   settings of [lock_dir_config]. *)
let solve
      ~name
      ~(lock_dir_config : Workspace.Lock_dir.t)
      ~project_pins
      ~preferred_versions
      ~local_package
  =
  let open Memo.O in
  let* solver_env_from_current_system =
    Pkg.Pkg_common.poll_solver_env_from_current_system () |> Memo.of_reproducible_fiber
  and* workspace = Workspace.workspace ()
  and* dune_version = Source_tree.root_dune_version () in
  let lock_dir =
    let path =
      Dune_rules.Lock_dir.tool_external_lock_dir name
      |> Dune_pkg.Pkg_workspace.dev_tool_path_to_source_dir
    in
    { lock_dir_config with path }
  in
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
         ~preferred_versions
         ~solver_env_from_current_system
         ~version_preference:None
         ~lock_dirs:[ lock_dir ]
         ~print_perf_stats:false
         ~portable_lock_dir:false
  in
  Dune_engine.Fs_memo.invalidate_cache
    (External (Dune_rules.Lock_dir.tool_external_lock_dir name))
;;

let lock_tool_group (group : Workspace.Tool_group.t) =
  let open Memo.O in
  let name = Workspace.Tool_group.name group in
  let* lock_dir_config, project_pins, preferred_versions =
    match group.lock_dir with
    | Lock_dir lock_dir -> Memo.return (lock_dir, Pin.DB.empty, Package_name.Map.empty)
    | Inherit { context = _, context; shared_packages = _ } ->
      let+ lock_dir_config =
        let+ workspace = Workspace.workspace ()
        and+ path = Dune_rules.Lock_dir.get_path context in
        Option.value path ~default:(Path.source Dune_rules.Lock_dir.default_source_path)
        |> Workspace.lock_dir workspace
      and+ project_pins = Pkg.Lock.project_pins
      and+ parent = Dune_rules.Lock_dir.parent_lock_dir group ~context
      and+ platform = Dune_rules.Lock_dir.Sys_vars.solver_env in
      let preferred_versions =
        Lock_dir.packages_on_platform parent ~platform
        |> Package_name.Map.map ~f:(fun (pkg : Lock_dir.Pkg.t) -> pkg.info.version)
      in
      lock_dir_config, project_pins, preferred_versions
  and* local_package = Dune_rules.Lock_dir.tool_group_package group in
  solve ~name ~lock_dir_config ~project_pins ~preferred_versions ~local_package
;;

(* Lock [group] when its lock dir is missing or out of sync. *)
let lock_tool_group_if_stale group =
  let open Memo.O in
  let lock_dir =
    Dune_rules.Lock_dir.tool_external_lock_dir (Workspace.Tool_group.name group)
  in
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
;;

let lock_dev_tool dev_tool =
  Memo.O.(Dune_rules.Lock_dir.dev_tool_group dev_tool >>= lock_tool_group_if_stale)
;;

let lock_dev_tool_if_enabled dev_tool =
  match Config.get Dune_rules.Compile_time.lock_dev_tools with
  | `Enabled -> lock_dev_tool dev_tool
  | `Disabled -> Memo.return ()
;;
