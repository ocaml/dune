open Import
module Pkg_dev_tool = Dune_rules.Pkg_dev_tool

(* The directories with the executables of the tool groups that are usable from
   the default context. *)
let tool_bin_dirs () =
  let open Memo.O in
  let+ groups = Dune_rules.Lock_dir.tool_groups () in
  List.filter groups ~f:(fun group ->
    Workspace.Tool_group.usable_from group Context_name.default)
  |> List.concat_map ~f:(fun (group : Workspace.Tool_group.t) ->
    let name = Workspace.Tool_group.name group in
    List.map
      group.tools
      ~f:(fun (_, { Workspace.Tool_group.dependency = { name = package; _ }; _ }) ->
        Path.Build.relative (Pkg_dev_tool.package_target_dir name package) "bin"
        |> Path.build))
;;

(* Build the tool groups computed by [groups], through the build server if one is
   running. *)
let install ~common ~config builder groups =
  let open Fiber.O in
  let markers =
    let open Memo.O in
    groups
    >>| List.map ~f:(fun group ->
      Workspace.Tool_group.name group |> Pkg_dev_tool.installed_marker |> Path.build)
  in
  match Global_lock.lock () with
  | Error lock_held_by ->
    Scheduler_setup.no_build_no_rpc ~config (fun () ->
      let* markers = Memo.run markers in
      Rpc.Rpc_common.build_files ~config ~lock_held_by builder markers)
  | Ok () ->
    Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
      Build.run_build_system ~action_runner:None ~request:(fun _build_system ->
        let open Action_builder.O in
        Action_builder.of_memo markers >>= Action_builder.paths))
;;

(* The tool group called [name], or else the one providing the executable
   [name]. *)
let tool_group_of_name name =
  let open Memo.O in
  let+ groups = Dune_rules.Lock_dir.tool_groups () in
  match
    List.find groups ~f:(fun group ->
      String.equal (Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group)) name)
  with
  | Some group -> group
  | None ->
    (match Dune_rules.Lock_dir.find_executable groups name with
     | Some (group, _) -> group
     | None ->
       User_error.raise
         [ Pp.textf "%S is neither a tool group nor a builtin tool." name ]
         ~hints:[ Pp.text "Declare it with a (tool_group ...) stanza in dune-workspace." ])
;;

(* The tool groups [names], or all the ones declared in the workspace when
   [names] is empty. *)
let tool_groups_of_names names =
  let open Memo.O in
  match names with
  | _ :: _ -> Memo.List.map names ~f:tool_group_of_name
  | [] ->
    let+ workspace = Workspace.workspace () in
    workspace.tool_groups
;;

let exe_path group package exe =
  Pkg_dev_tool.package_exe_path (Workspace.Tool_group.name group) package exe
  |> Path.build
;;

let installed_exe_path group package exe =
  let is_excluded =
    match
      Workspace.Tool_group.name group
      |> Pkg_dev_tool.installed_marker
      |> Path.build
      |> Io.lines_of_file
    with
    | Ok packages ->
      not (List.exists packages ~f:(String.equal (Package.Name.to_string package)))
    | Error _ ->
      (* Something only needed one package of the group. *)
      false
  in
  let path = exe_path group package exe in
  Option.some_if ((not is_excluded) && Fpath.exists (Path.to_string path)) path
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
    install ~common ~config builder (tool_groups_of_names names)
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
    let tool = ref None in
    install
      ~common
      ~config
      builder
      (let open Memo.O in
       let+ group, package = Dune_rules.Lock_dir.tool_of_executable exe
       and+ bin_dirs = tool_bin_dirs () in
       tool := Some (group, package, bin_dirs);
       [ group ]);
    let exe_path, bin_dirs =
      match
        let open Option.O in
        let* group, package, bin_dirs = !tool in
        let+ path = installed_exe_path group package exe in
        path, bin_dirs
      with
      | Some (path, bin_dirs) -> path, bin_dirs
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
      (List.fold_left bin_dirs ~init:Env.initial ~f:(fun env dir ->
         Env_path.cons env ~dir))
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
        let open Fiber.O in
        let+ group, package = Memo.run (Dune_rules.Lock_dir.tool_of_executable exe) in
        if allow_not_installed
        then Some (exe_path group package exe)
        else installed_exe_path group package exe)
    in
    match path with
    | Some path -> print_endline (Path.to_absolute_filename path)
    | None -> User_error.raise [ Pp.textf "%s is not installed as a dev tool" exe ]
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
    let lock_dir_bin_dirs, tool_bin_dirs =
      Scheduler_setup.no_build_no_rpc ~config (fun () ->
        Memo.run
          (Memo.both
             (Dune_rules.Pkg_rules.bin_paths_for_packages
                ~packages:Package.Name.Selection.All
                Context_name.default)
             (tool_bin_dirs ())))
    in
    if fish
    then (
      let space_separated_paths =
        String.concat_map
          (tool_bin_dirs @ lock_dir_bin_dirs)
          ~sep:" "
          ~f:Path.to_string_maybe_quoted
      in
      print_endline (sprintf "fish_add_path --prepend %s" space_separated_paths))
    else (
      let initial_path = Env.get Env.initial Env_path.var in
      let new_path =
        List.fold_left
          (List.rev lock_dir_bin_dirs @ tool_bin_dirs)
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
