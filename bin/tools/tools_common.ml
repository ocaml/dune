open Import
module Pkg_dev_tool = Dune_rules.Pkg_dev_tool

let dev_tool_bin_dirs =
  List.map Pkg_dev_tool.all ~f:(fun tool ->
    Pkg_dev_tool.exe_path tool |> Path.Build.parent_exn |> Path.build)
;;

let add_dev_tools_to_path env =
  List.fold_left dev_tool_bin_dirs ~init:env ~f:(fun acc dir -> Env_path.cons acc ~dir)
;;

let dev_tool_exe_path dev_tool = Path.build @@ Pkg_dev_tool.exe_path dev_tool

(* Ensure all fs events are flushed so that the daemon sees any lockdir change,
   then build [paths]. *)
let build_files_after_locking ~config ~lock_held_by builder paths =
  let open Fiber.O in
  let* (_ : [ `Ok | `Not_in_watch_mode ]) =
    Rpc.Rpc_common.fire_request
      ~name:"flush_file_watcher"
      ~wait:false
      ~warn_forwarding:false
      ~lock_held_by
      builder
      Dune_rpc.Procedures.Public.flush_file_watcher
      ()
  in
  Rpc.Rpc_common.build_files ~config ~lock_held_by builder paths
;;

let build_dev_tool_directly dev_tool =
  let open Fiber.O in
  let+ result =
    Build.run_build_system
      ~action_runner:None
      ~run_id:Dune_engine.Run_id.Batch
      ~request:(fun _build_system ->
        let open Action_builder.O in
        let* () = dev_tool |> Lock_dev_tool.lock_dev_tool |> Action_builder.of_memo in
        (* Make sure the tool's lockdir is generated before building the tool. *)
        Action_builder.path (dev_tool_exe_path dev_tool))
  in
  match result with
  | Error `Already_reported -> raise Dune_util.Report_error.Already_reported
  | Ok () -> ()
;;

let lock_and_build_dev_tool ~common ~config builder dev_tool =
  let open Fiber.O in
  match Global_lock.lock () with
  | Error lock_held_by ->
    Scheduler_setup.no_build_no_rpc ~config (fun () ->
      let* () = Lock_dev_tool.lock_dev_tool dev_tool |> Memo.run in
      let path = dev_tool_exe_path dev_tool in
      build_files_after_locking ~config ~lock_held_by builder [ path ])
  | Ok () ->
    Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
      build_dev_tool_directly dev_tool)
;;

let run_dev_tool workspace_root dev_tool ~args =
  let exe_name = Pkg_dev_tool.exe_name dev_tool in
  let exe_path_string = Path.to_string (dev_tool_exe_path dev_tool) in
  Console.print_user_message
    (Dune_rules.Pkg_build_progress.format_user_message
       ~verb:"Running"
       ~object_:(User_message.command (String.concat ~sep:" " (exe_name :: args))));
  Console.finish ();
  let env = add_dev_tools_to_path Env.initial in
  Util.restore_cwd_and_execve workspace_root exe_path_string args env
;;

let lock_build_and_run_dev_tool ~common ~config builder dev_tool ~args =
  lock_and_build_dev_tool ~common ~config builder dev_tool;
  run_dev_tool (Common.root common) dev_tool ~args
;;

let which_command dev_tool =
  let exe_path = dev_tool_exe_path dev_tool in
  let exe_name = Pkg_dev_tool.exe_name dev_tool in
  let term =
    let+ builder = Common.Builder.term
    and+ allow_not_installed =
      Arg.(
        value
        & flag
        & info
            [ "allow-not-installed" ]
            ~doc:
              (Some
                 (sprintf
                    "If %s is not installed as a dev tool, still print where it would be \
                     installed."
                    exe_name)))
    in
    let _ : Common.t * Dune_config_file.Dune_config.t = Common.init builder in
    if allow_not_installed || Fpath.exists (Path.to_string exe_path)
    then print_endline (Path.to_string exe_path)
    else User_error.raise [ Pp.textf "%s is not installed as a dev tool" exe_name ]
  in
  let info =
    let doc =
      sprintf
        "Prints the path to the %s dev tool executable if it exists, errors out \
         otherwise."
        exe_name
    in
    Cmd.info exe_name ~doc
  in
  Cmd.v info term
;;

(* Lock the tool [name], a tool group declared in the workspace or else a
   builtin dev tool, and return the paths to build to install it. *)
let lock_tool name =
  let open Memo.O in
  let* workspace = Workspace.workspace () in
  match
    List.find workspace.tool_groups ~f:(fun group ->
      String.equal (Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group)) name)
  with
  | Some group ->
    let* () = Lock_dev_tool.lock_tool_group group in
    (match group.lock_dir with
     | Inherit _ ->
       Dune_rules.Pkg_rules.tool_group_target_dirs Context_name.default group
     | Lock_dir _ ->
       let tool_name = Workspace.Tool_group.name group in
       let+ packages = Dune_rules.Lock_dir.tool_group_tools group in
       List.map packages ~f:(fun package ->
         Path.build (Pkg_dev_tool.package_target_dir tool_name package)))
  | None ->
    (match
       List.find Pkg_dev_tool.all ~f:(fun dev_tool ->
         String.equal (Pkg_dev_tool.exe_name dev_tool) name)
     with
     | Some dev_tool ->
       let+ () = Lock_dev_tool.lock_dev_tool dev_tool in
       [ dev_tool_exe_path dev_tool ]
     | None ->
       User_error.raise
         [ Pp.textf "%S is neither a tool group nor a builtin tool." name ]
         ~hints:[ Pp.text "Declare it with a (tool_group ...) stanza in dune-workspace." ])
;;

(* Lock the tools [names], or all the tool groups declared in the workspace when
   [names] is empty, and return the build paths needed to install them. *)
let lock_tools names =
  let open Memo.O in
  let* names =
    match names with
    | _ :: _ -> Memo.return names
    | [] ->
      let+ workspace = Workspace.workspace () in
      List.map workspace.tool_groups ~f:(fun group ->
        Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group))
  in
  Memo.List.map names ~f:lock_tool >>| List.concat
;;

let install_command =
  let term =
    let+ builder = Common.Builder.term
    and+ names =
      Arg.(
        value
        & pos_all string []
        & info
            []
            ~docv:"TOOL"
            ~doc:
              (Some
                 "The tool groups or builtin tools to install. Without any, all the tool \
                  groups declared in the workspace are installed."))
    in
    let common, config = Common.init builder in
    match Global_lock.lock () with
    | Error lock_held_by ->
      Scheduler_setup.no_build_no_rpc ~config (fun () ->
        let open Fiber.O in
        let* paths = Memo.run (lock_tools names) in
        build_files_after_locking ~config ~lock_held_by builder paths)
    | Ok () ->
      Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
        let open Fiber.O in
        let+ result =
          Build.run_build_system
            ~action_runner:None
            ~run_id:Dune_engine.Run_id.Batch
            ~request:(fun _build_system ->
              let open Action_builder.O in
              Action_builder.of_memo (lock_tools names) >>= Action_builder.paths)
        in
        match result with
        | Error `Already_reported -> raise Dune_util.Report_error.Already_reported
        | Ok () -> ())
  in
  let info =
    let doc = "Install tool groups declared in the workspace, or builtin tools." in
    Cmd.info "install" ~doc
  in
  Cmd.v info term
;;

let exec_command dev_tool =
  let exe_name = Pkg_dev_tool.exe_name dev_tool in
  let term =
    let+ builder = Common.Builder.term
    (* CR-someday Alizter: document this option *)
    and+ args = Arg.(value & pos_all string [] (info [] ~docv:"ARGS" ~doc:None)) in
    let common, config = Common.init builder in
    lock_build_and_run_dev_tool ~common ~config builder dev_tool ~args
  in
  let info =
    let doc =
      sprintf
        {|Wrapper for running %s intended to be run automatically
          by a text editor. All positional arguments will be passed to the
          %s executable (pass flags to %s after the '--'
          argument, such as 'dune tools exec %s -- --help').|}
        exe_name
        exe_name
        exe_name
        exe_name
    in
    Cmd.info exe_name ~doc
  in
  Cmd.v info term
;;

let env_command =
  let term =
    let+ builder = Common.Builder.term
    and+ fish =
      Arg.(
        value
        & flag
        & info
            [ "fish" ]
            ~doc:(Some "Print command for the fish shell rather than POSIX shells"))
    in
    let _common, config = Common.init builder in
    let lock_dir_bin_dirs, tool_group_bin_dirs =
      Scheduler_setup.no_build_no_rpc ~config (fun () ->
        Memo.run
          (let open Memo.O in
           let+ lock_dir_bin_dirs =
             Dune_rules.Pkg_rules.bin_paths_for_packages
               ~packages:Package.Name.Selection.All
               Context_name.default
           and+ workspace = Workspace.workspace () in
           let tool_group_bin_dirs =
             (* This environment is the default context's. *)
             List.filter workspace.tool_groups ~f:(fun group ->
               Workspace.Tool_group.usable_from group Context_name.default)
             |> List.concat_map ~f:(fun group ->
               let name = Workspace.Tool_group.name group in
               List.map
                 group.tools
                 ~f:(fun (_, { Dune_lang.Package_dependency.name = package; _ }) ->
                   Path.build
                     (Path.Build.relative
                        (Pkg_dev_tool.package_target_dir name package)
                        "bin")))
           in
           lock_dir_bin_dirs, tool_group_bin_dirs))
    in
    let dev_tool_bin_dirs = tool_group_bin_dirs @ dev_tool_bin_dirs in
    if fish
    then (
      let space_separated_paths =
        List.map (dev_tool_bin_dirs @ lock_dir_bin_dirs) ~f:Path.to_string_maybe_quoted
        |> String.concat ~sep:" "
      in
      print_endline (sprintf "fish_add_path --prepend %s" space_separated_paths))
    else (
      let initial_path = Env.get Env.initial Env_path.var in
      let new_path =
        List.fold_left
          (List.rev lock_dir_bin_dirs @ dev_tool_bin_dirs)
          ~init:initial_path
          ~f:(fun acc bin_dir -> Some (Bin.cons_path bin_dir ~_PATH:acc))
      in
      match new_path with
      | None -> ()
      | Some new_path ->
        print_endline (sprintf "export %s=%s" (Env.Var.to_string Env_path.var) new_path))
  in
  let info =
    let doc =
      "Print a command which can be eval'd to enter an environment where all tools are \
       runnable as commands."
    in
    Cmd.info "env" ~doc
  in
  Cmd.v info term
;;
