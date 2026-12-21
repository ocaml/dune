open Import
module Pkg_dev_tool = Dune_rules.Pkg_dev_tool

let dev_tool_bin_dirs =
  List.map Pkg_dev_tool.all ~f:(fun tool ->
    Pkg_dev_tool.exe_path tool |> Path.Build.parent_exn |> Path.build)
;;

let add_dev_tools_to_path env =
  List.fold_left dev_tool_bin_dirs ~init:env ~f:(fun acc dir -> Env_path.cons acc ~dir)
;;

(* Ensure all fs events are flushed so that the daemon sees any lockdir change,
   then build [paths]. *)
let build_files_after_locking ~config ~lock_held_by builder paths =
  let open Fiber.O in
  let* (_ : [ `Ok | `Not_in_watch_mode ]) =
    Rpc.Rpc_common.fire_request
      ~name:"flush_file_watcher"
      ~wait:false
      ~lock_held_by
      builder
      Dune_rpc.Procedures.Public.flush_file_watcher
      ()
  in
  Rpc.Rpc_common.build_files ~config ~lock_held_by builder paths
;;

(* Run [lock], which locks tools and returns the paths to build to install
   them, then build these paths, through the build server if one is running.
   Returns the built paths. *)
let lock_and_build ~common ~config builder lock =
  let open Fiber.O in
  match Global_lock.lock () with
  | Error lock_held_by ->
    Scheduler_setup.no_build_no_rpc ~config (fun () ->
      let* paths = Memo.run lock in
      let+ () = build_files_after_locking ~config ~lock_held_by builder paths in
      paths)
  | Ok () ->
    Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
      let built = ref [] in
      let+ result =
        Build.run_build_system
          ~action_runner:None
          ~run_id:Dune_engine.Run_id.Batch
          ~request:(fun _build_system ->
            let open Action_builder.O in
            let* paths = Action_builder.of_memo lock in
            built := paths;
            Action_builder.paths paths)
      in
      match result with
      | Error `Already_reported -> raise Dune_util.Report_error.Already_reported
      | Ok () -> !built)
;;

(* The tool group providing the executable [exe]. *)
let tool_group_of_executable exe =
  let open Memo.O in
  let+ groups = Dune_rules.Lock_dir.tool_groups () in
  match
    List.filter groups ~f:(fun (group : Workspace.Tool_group.t) ->
      List.exists group.tools ~f:(fun (_, (tool : Workspace.Tool_group.tool)) ->
        List.exists tool.executables ~f:(fun (_, executable) ->
          String.equal executable exe)))
  with
  | [] -> None
  | [ group ] -> Some group
  | groups ->
    User_error.raise
      [ Pp.textf
          "Executable %S is provided by several tool groups: %s."
          exe
          (List.map groups ~f:(fun group ->
             Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group))
           |> String.concat ~sep:", ")
      ]
;;

(* The paths to build to install the tools of [group]. *)
let tool_group_paths group =
  let open Memo.O in
  let name = Workspace.Tool_group.name group in
  let+ packages = Dune_rules.Lock_dir.tool_group_tools group in
  List.map packages ~f:(fun package ->
    Path.build (Pkg_dev_tool.package_target_dir name package))
;;

(* Lock the tool [name], a tool group or an executable one provides, and return
   the paths to build to install it. *)
let lock_tool name =
  let open Memo.O in
  let* group =
    let* groups = Dune_rules.Lock_dir.tool_groups () in
    match
      List.find groups ~f:(fun group ->
        String.equal (Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group)) name)
    with
    | Some group -> Memo.return (Some group)
    | None -> tool_group_of_executable name
  in
  match group with
  | Some group ->
    let* () = Lock_dev_tool.lock_tool_group group in
    tool_group_paths group
  | None ->
    User_error.raise
      [ Pp.textf "%S is neither a tool group nor a builtin tool." name ]
      ~hints:[ Pp.text "Declare it with a (tool_group ...) stanza in dune-workspace." ]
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
    let (_ : Path.t list) = lock_and_build ~common ~config builder (lock_tools names) in
    ()
  in
  let info =
    let doc = "Install tool groups declared in the workspace, or builtin tools." in
    Cmd.info "install" ~doc
  in
  Cmd.v info term
;;

let exec_command =
  let term =
    let+ builder = Common.Builder.term
    and+ exe =
      Arg.(
        required
        & pos 0 (some string) None
        & info [] ~docv:"EXECUTABLE" ~doc:(Some "The executable to run."))
    and+ args =
      Arg.(
        value
        & pos_right 0 string []
        & info
            []
            ~docv:"ARGS"
            ~doc:
              (Some
                 "Arguments passed to the executable. Pass flags after '--', such as \
                  'dune tools exec ocamlformat -- --help'."))
    in
    let common, config = Common.init builder in
    let dirs =
      lock_and_build
        ~common
        ~config
        builder
        (let open Memo.O in
         tool_group_of_executable exe
         >>= function
         | None ->
           User_error.raise [ Pp.textf "No tool group provides the executable %S." exe ]
         | Some group ->
           let* () = Lock_dev_tool.lock_tool_group_if_stale group in
           tool_group_paths group)
    in
    let exe_path =
      match
        List.find_map dirs ~f:(fun dir ->
          let path = Path.L.relative dir [ "bin"; exe ] in
          Option.some_if (Fpath.exists (Path.to_string path)) path)
      with
      | Some path -> path
      | None ->
        User_error.raise
          [ Pp.textf "The tool group providing %S did not install it." exe ]
    in
    Console.print_user_message
      (Dune_rules.Pkg_build_progress.format_user_message
         ~verb:"Running"
         ~object_:(User_message.command (String.concat ~sep:" " (exe :: args))));
    Console.finish ();
    Util.restore_cwd_and_execve
      (Common.root common)
      (Path.to_string exe_path)
      args
      (add_dev_tools_to_path Env.initial)
  in
  let info =
    let doc =
      "Run an executable provided by a tool group, locking and building it first if \
       needed."
    in
    Cmd.info "exec" ~doc
  in
  Cmd.v info term
;;

let which_command =
  let term =
    let+ builder = Common.Builder.term
    and+ exe =
      Arg.(
        required
        & pos 0 (some string) None
        & info [] ~docv:"EXECUTABLE" ~doc:(Some "The executable to locate."))
    and+ allow_not_installed =
      Arg.(
        value
        & flag
        & info
            [ "allow-not-installed" ]
            ~doc:
              (Some
                 "If the executable is not installed, still print where it would be \
                  installed."))
    in
    let _common, config = Common.init builder in
    let path =
      Scheduler_setup.no_build_no_rpc ~config (fun () ->
        Memo.run
          (let open Memo.O in
           tool_group_of_executable exe
           >>| function
           | None ->
             User_error.raise [ Pp.textf "No tool group provides the executable %S." exe ]
           | Some group ->
             let _, { Workspace.Tool_group.dependency = { name = package; _ }; _ } =
               List.find_exn
                 group.tools
                 ~f:(fun (_, (tool : Workspace.Tool_group.tool)) ->
                   List.exists tool.executables ~f:(fun (_, executable) ->
                     String.equal executable exe))
             in
             Path.build
               (Path.Build.L.relative
                  (Pkg_dev_tool.package_target_dir
                     (Workspace.Tool_group.name group)
                     package)
                  [ "bin"; exe ])))
    in
    if allow_not_installed || Fpath.exists (Path.to_string path)
    then print_endline (Path.to_absolute_filename path)
    else User_error.raise [ Pp.textf "%s is not installed as a dev tool" exe ]
  in
  let info =
    let doc = "Print the path to an executable provided by a tool group." in
    Cmd.info "which" ~doc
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
                 ~f:
                   (fun
                     (_, { Workspace.Tool_group.dependency = { name = package; _ }; _ })
                   ->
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
