open Import

let find_group (workspace : Workspace.t) name =
  match
    List.find
      ~f:(fun tool_group ->
        String.equal
          name
          (Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name tool_group)))
      workspace.tool_groups
  with
  | Some group -> group
  | None ->
    User_error.raise
      [ Pp.textf "Tool group %S is not declared in the workspace." name ]
      ~hints:[ Pp.text "Add a (tool_group ...) stanza to dune-workspace." ]
;;

let lock name ~portable_lock_dir =
  let open Fiber.O in
  let* ( workspace
       , dune_version
       , local_packages
       , project_pins
       , (request : Pkg.Lock.lock_dir_request) )
    =
    Memo.run
      (let open Memo.O in
       let* workspace = Workspace.workspace ()
       and* dune_version = Source_tree.root_dune_version () in
       let group = find_group workspace name in
       let path =
         Dune_rules.Lock_dir.tool_external_lock_dir (Workspace.Tool_group.name group)
         |> Dune_pkg.Pkg_workspace.dev_tool_path_to_source_dir
       in
       let* root = Dune_rules.Lock_dir.tool_group_package group in
       let local_packages = Package_name.Map.singleton root.name root in
       match group.lock_dir with
       | Inherit { context = _, context; shared_packages } ->
         let+ request, project_pins =
           Lock_dev_tool.inherit_lock_request group ~context ~shared_packages
         in
         workspace, dune_version, local_packages, project_pins, request
       | Lock_dir lock_dir ->
         Memo.return
           ( workspace
           , dune_version
           , local_packages
           , Dune_pkg.Pin.DB.empty
           , { Pkg.Lock.lock_dir = { lock_dir with path }
             ; provided = Package_name.Map.empty
             ; parent = Package_name.Map.empty
             } ))
  in
  let* solver_env_from_current_system =
    Pkg.Pkg_common.poll_solver_env_from_current_system ()
  in
  Pkg.Lock.solve
    workspace
    ~dune_version
    ~local_packages
    ~project_pins
    ~solver_env_from_current_system
    ~version_preference:None
    ~lock_dirs:[ request ]
    ~print_perf_stats:false
    ~portable_lock_dir
;;

let term =
  let+ builder = Common.Builder.term
  and+ tools_arg =
    Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"TOOL_GROUP" ~doc:(Some "Name of the tool group to lock"))
  in
  let builder = Common.Builder.forbid_builds builder in
  let common, config = Common.init builder in
  Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
    let portable_lock_dir =
      match Config.get Dune_rules.Compile_time.portable_lock_dir with
      | `Enabled -> true
      | `Disabled -> false
    in
    lock ~portable_lock_dir tools_arg)
;;

let info =
  let doc = "Lock a tool group declared in dune-workspace" in
  Cmd.info "lock" ~doc
;;

let command = Cmd.v info term
