open Import

let doc = "Execute a command in a similar environment as if installation was performed."

let man =
  [ `S "DESCRIPTION"
  ; `P
      {|$(b,dune exec -- COMMAND) should behave in the same way as if you
          do:|}
  ; `Pre "  \\$ dune install\n  \\$ COMMAND"
  ; `P
      {|In particular if you run $(b,dune exec ocaml), you will have
          access to the libraries defined in the workspace using your usual
          directives ($(b,#require) for instance)|}
  ; `P
      {|When a leading / is present in the command (absolute path), then the
          path is interpreted as an absolute path|}
  ; `P
      {|When a / is present at any other position (relative path), then the
          path is interpreted as relative to the build context + current
          working directory (or the value of $(b,--root) when ran outside of
          the project root)|}
  ; `S "PASSING ARGUMENTS"
  ; `P
      {|Options accepted by $(b,dune exec) and options accepted by the
          executed program share the same command line. If an argument to the
          program starts with $(b,-), separate it from Dune's options with
          $(b,--):|}
  ; `Pre "  \\$ dune exec PROG -- --program-option"
  ; `P {|Equivalently, put the separator before the whole command:|}
  ; `Pre "  \\$ dune exec -- PROG --program-option"
  ; `Blocks Common.help_secs
  ; Common.examples
      [ "Run the executable named `my_exec'", "dune exec my_exec"
      ; ( "Run the executable defined in `foo.ml' with the argument `arg'"
        , "dune exec -- ./foo.exe arg" )
      ; ( "Pass an option to the executed program"
        , "dune exec ./foo.exe -- --program-option" )
      ]
  ]
;;

let info = Cmd.info "exec" ~doc ~man

module Cmd_arg = struct
  type t =
    | Expandable of Dune_lang.String_with_vars.t * string
    | Terminal of string

  let parse s =
    match Arg.conv_parser Arg.dep s with
    | Ok (File sw) when Dune_lang.String_with_vars.has_pforms sw -> Expandable (sw, s)
    | _ -> Terminal s
  ;;

  let pp pps = function
    | Expandable (_, s) -> Format.fprintf pps "%s" s
    | Terminal s -> Format.fprintf pps "%s" s
  ;;

  let expand t ~root ~sctx =
    let open Memo.O in
    match t with
    | Terminal s -> Memo.return s
    | Expandable (sw, _) ->
      let+ path, _ =
        Target.expand_path_from_root root sctx sw
        |> Action_builder.evaluate_and_collect_facts
      in
      let context = Dune_rules.Super_context.context sctx in
      (* TODO Why are we stringifying this path? *)
      Path.to_string (Path.build (Path.Build.relative (Context.build_dir context) path))
  ;;

  let conv = Arg.conv ((fun s -> Ok (parse s)), pp)
end

let not_found ~hints ~prog =
  User_error.raise
    ~hints
    [ Pp.concat
        ~sep:Pp.space
        [ Pp.text "Program"; User_message.command prog; Pp.text "not found!" ]
    ]
;;

let not_found_with_suggestions ~dir ~prog =
  let open Memo.O in
  let+ hints =
    (* Good candidates for the "./x.exe" instead of "x.exe" error are
       executables present in the current directory. Note: we do not
       check directory targets here; even if they do indeed include a
       matching executable, they would be located in a subdirectory of
       [dir], so it's unclear if that's what the user wanted. *)
    let+ candidates =
      let+ filename_set = Build_system.files_of ~dir:(Path.build dir) in
      Filename_set.filenames filename_set
      |> Filename.Array.Set.to_list
      |> List.filter ~f:(fun filename ->
        let ext = Filename.extension filename in
        Filename.Extension.Or_empty.check ext Filename.Extension.exe)
      |> List.map ~f:(fun filename -> "./" ^ Filename.to_string filename)
    in
    User_message.did_you_mean prog ~candidates
  in
  not_found ~hints ~prog
;;

let program_not_built_yet prog =
  User_error.raise
    [ Pp.concat
        ~sep:Pp.space
        [ Pp.text "Program"
        ; User_message.command prog
        ; Pp.text "isn't built yet. You need to build it first or remove the"
        ; User_message.command "--no-build"
        ; Pp.text "option."
        ]
    ]
;;

(* Cons the workspace's install staging dir ([_build/install/<ctx>/]) onto
   the env's path-like vars (OCAMLPATH, PATH, etc.) for [dune exec]. This
   does NOT trigger any build; if the staging dir isn't populated (no
   [@install] was run), the entries on the path simply don't resolve. The
   point is to preserve the old [dune exec] contract that workspace
   libraries are visible via OCAMLPATH to anything the binary delegates to
   (findlib, ocamlfind, dune-site's plugin lookup, etc.). Per-action rule
   envs are unaffected — only [dune exec]'s own env extension. *)
let extend_with_staging_env context base =
  let staging = Install.Context.dir ~context in
  let roots = Install.Roots.opam_from_prefix staging ~relative:Path.Build.relative in
  Install.Roots.add_to_env roots base
;;

let build_prog ~no_rebuild ~prog p =
  if no_rebuild
  then
    if Fpath.exists (Path.to_string p) then Memo.return p else program_not_built_yet prog
  else
    let open Memo.O in
    let+ () = Build_system.build_file p in
    p
;;

let tool_of_context context ~prog =
  let open Memo.O in
  let+ workspace = Workspace.workspace () in
  let groups =
    List.filter workspace.tool_groups ~f:(fun group ->
      Workspace.Tool_group.usable_from group context)
  in
  Dune_rules.Lock_dir.find_executable groups prog
;;

(* Look up the group from the executables it declares, so that only the group
   providing [prog] is locked. *)
let tool_group_binary sctx ~no_rebuild ~prog =
  let open Memo.O in
  let context = Super_context.context sctx |> Context.name in
  tool_of_context context ~prog
  >>= function
  | None -> Memo.return None
  | Some (group, package) when no_rebuild ->
    Memo.return (Tools.Tools_common.installed_exe_path group package prog)
  | Some (group, package) ->
    let* packages = Dune_rules.Lock_dir.tool_group_tools group in
    if List.mem packages package ~equal:Package.Name.equal
    then
      let+ binaries =
        Dune_rules.Pkg_rules.tool_binaries (Workspace.Tool_group.name group) package
      in
      Filename.Map.find binaries (Filename.of_string_exn prog)
    else Memo.return None
;;

let dir_of_context (root : Workspace_root.t) sctx =
  let context = Dune_rules.Super_context.context sctx in
  Path.Build.relative (Context.build_dir context) root.reach_from_root_prefix
;;

(* [Build_system.file_exists] builds the directory target of an installed tool,
   and locks the tool first. *)
let program_exists ~no_rebuild path =
  if
    no_rebuild
    && Path.is_descendant
         path
         ~of_:(Path.build (Dune_rules.Pkg_dev_tool.install_path_base ()))
  then Memo.return (Fpath.exists (Path.to_string path))
  else Build_system.file_exists path
;;

let get_path root sctx ~no_rebuild ~prog =
  if
    String.equal (Filename.basename prog) Filename.current_dir_name
    || String.equal (Filename.basename prog) Filename.parent_dir_name
  then not_found ~hints:[] ~prog;
  let open Memo.O in
  let dir = dir_of_context root sctx in
  match Filename.analyze_program_name prog with
  | In_path ->
    Super_context.resolve_program_memo sctx ~dir ~loc:None prog
    >>= (function
     | Ok p when Path.is_in_build_dir p -> Memo.return p
     | resolved ->
       tool_group_binary sctx ~no_rebuild ~prog
       >>= (function
        | Some p -> Memo.return p
        | None ->
          (match resolved with
           | Ok p -> Memo.return p
           | Error (_ : Action.Prog.Not_found.t) -> not_found_with_suggestions ~dir ~prog)))
  | Relative_to_current_dir ->
    let path = Path.relative_to_source_in_build_or_external ~dir prog in
    program_exists ~no_rebuild path
    >>= (function
     | true -> Memo.return path
     | false -> not_found_with_suggestions ~dir ~prog)
  | Absolute ->
    let path =
      Path.of_string prog
      |> Path.Expert.try_localize_external
      |> Path.to_string
      |> Path.relative_to_source_in_build_or_external ~dir
    in
    if Path.equal (Path.external_ Path.External.root) path
    then not_found ~hints:[] ~prog
    else
      program_exists ~no_rebuild path
      >>= (function
       | true -> Memo.return path
       | false -> not_found_with_suggestions ~dir ~prog)
;;

let get_path_and_build_if_necessary root sctx ~no_rebuild ~prog =
  let open Memo.O in
  let* path = get_path root sctx ~no_rebuild ~prog in
  match Filename.analyze_program_name prog with
  | In_path | Relative_to_current_dir -> build_prog ~no_rebuild ~prog path
  | Absolute -> Memo.return path
;;

(* Similar to [get_path_and_build_if_necessary] but doesn't require the build
   system (ie. it sequences with [Fiber] rather than with [Memo]) and builds
   targets via an RPC server. Some functionality is not available but it can be
   run concurrently while a second Dune process holds the global build
   directory lock.

   Returns the absolute path to the executable. *)
let build_prog_via_rpc_if_necessary
      ~context
      ~dir
      ~config
      ~no_rebuild
      builder
      lock_held_by
      prog
  =
  match Filename.analyze_program_name prog with
  | In_path ->
    (* This case is reached if [dune exec] is passed the name of an
       executable (rather than a path to an executable). When dune is running
       directly, dune will try to resolve the executbale name within the public
       executables defined in the current project and its dependencies, and
       only if no executable with the given name is found will dune then
       resolve the name within the $PATH variable instead. Looking up an
       executable's name within the current project requires running the
       build system, but running the build system is not allowed while
       another dune instance holds the global build directory lock. In this
       case dune will only resolve the executable's name within the tool groups
       of the workspace, which are known without running the build system, and
       $PATH.
       Because this behaviour is different from the default, print a warning
       so users are hopefully less surprised.
    *)
    User_warning.emit
      [ Pp.textf
          "As this is not the main instance of Dune it is unable to locate the \
           executable %S within this project. Dune will attempt to resolve the \
           executable's name within the tool groups and your PATH only."
          prog
      ];
    let open Fiber.O in
    let* tool = Memo.run (tool_of_context context ~prog) in
    let+ tool_path =
      match tool with
      | None -> Fiber.return None
      | Some (group, package) ->
        let+ () =
          if no_rebuild
          then Fiber.return ()
          else
            Rpc.Rpc_common.build_files
              ~config
              ~lock_held_by
              builder
              [ Workspace.Tool_group.name group
                |> Dune_rules.Pkg_dev_tool.installed_marker
                |> Path.build
              ]
        in
        Tools.Tools_common.installed_exe_path group package prog
    in
    (match tool_path with
     | Some path -> Path.to_absolute_filename path
     | None ->
       (match Bin.which ~path:(Env_path.path Env.initial) prog with
        | None -> not_found ~hints:[] ~prog
        | Some prog_path -> Path.to_absolute_filename prog_path))
  | Relative_to_current_dir ->
    let open Fiber.O in
    let path = Path.relative_to_source_in_build_or_external ~dir prog in
    let+ () =
      if no_rebuild
      then
        if Fpath.exists (Path.to_string path)
        then Fiber.return ()
        else program_not_built_yet prog
      else Rpc.Rpc_common.build_files ~config ~lock_held_by builder [ path ]
    in
    Path.to_absolute_filename path
  | Absolute ->
    if Fpath.exists (Path.to_string (Path.of_string prog))
    then Fiber.return prog
    else not_found ~hints:[] ~prog
;;

let prepare_exec_via_rpc_server
      ~common
      ~config
      ~prog
      ~args
      ~no_rebuild
      builder
      lock_held_by
  =
  let open Fiber.O in
  let ensure_terminal v =
    match (v : Cmd_arg.t) with
    | Terminal s -> s
    | Expandable (_, raw) ->
      (* Variables cannot be expanded without running the build system. *)
      User_error.raise
        [ Pp.textf
            "The term %S contains a variable but Dune is unable to expand variables when \
             building via RPC."
            raw
        ]
  in
  let context =
    match Common.x common with
    | None -> Context_name.default
    | Some toolchain -> Context_name.target Context_name.default ~toolchain
  in
  let args = List.map args ~f:ensure_terminal in
  let+ prog =
    let prog = ensure_terminal prog in
    let dir =
      Path.Build.relative
        (Context_name.build_dir context)
        (Common.prefix_target common "")
    in
    build_prog_via_rpc_if_necessary
      ~context
      ~dir
      ~config
      ~no_rebuild
      builder
      lock_held_by
      prog
  in
  prog, args, extend_with_staging_env context Env.initial
;;

let exec_building_directly ~common ~config ~context ~prog ~args ~no_rebuild =
  let root = Common.root common in
  let prepare () =
    let open Memo.O in
    let* sctx = Util.setup () >>| Dune_rules.Main.find_scontext_exn ~name:context in
    let expand = Cmd_arg.expand ~root ~sctx in
    let+ env =
      let dir = dir_of_context root sctx in
      Super_context.context_env_by_dir ~dir sctx
    and+ path =
      let* prog = expand prog in
      get_path_and_build_if_necessary root sctx ~no_rebuild ~prog
    and+ args = Memo.parallel_map args ~f:expand in
    path, args, extend_with_staging_env context env
  in
  match Common.watch common with
  | Yes Passive ->
    User_error.raise [ Pp.textf "passive watch mode is unsupported by exec" ]
  | Yes Eager ->
    let goal =
      Action_builder.of_memo
      @@ Memo.of_thunk
      @@ fun () ->
      let open Memo.O in
      Console.maybe_clear_screen ~details_hum:[];
      let* path, args, env = prepare () in
      Memo.of_non_reproducible_fiber
      @@ Dune_engine.Process.run_inherit_std_in_out
           ~dir:(Path.of_string Fpath.initial_cwd)
           ~env
           path
           args
      >>| function
      | 0 -> ()
      | exit_code -> Console.printf "Program exited with code [%d]" exit_code
    in
    Build.run_build_command_poll ~common ~config ~sticky_goal:(Some goal)
  | No ->
    let path, args, env =
      Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
        Build_system.run_exn prepare)
    in
    Util.restore_cwd_and_execve root (Path.to_string path) args env
;;

let term : unit Term.t =
  let+ builder = Common.Builder.term
  and+ context = Common.context_arg ~doc:(Some {|Run the command in this build context.|})
  and+ prog =
    (* CR-someday Alizter: document this option *)
    Arg.(required & pos 0 (some Cmd_arg.conv) None (Arg.info [] ~docv:"PROG" ~doc:None))
  and+ no_rebuild =
    Arg.(
      value
      & flag
      & info [ "no-build" ] ~doc:(Some "don't rebuild target before executing"))
  and+ args =
    (* CR-someday Alizter: document this option *)
    Arg.(value & pos_right 0 Cmd_arg.conv [] (Arg.info [] ~docv:"ARGS" ~doc:None))
  in
  (* TODO we should make sure to finalize the current backend before exiting dune.
     For watch mode, we should finalize the backend and then restart it in between
     runs. *)
  let common, config = Common.init_build builder in
  match Global_lock.lock () with
  | Error lock_held_by ->
    (match Common.watch common with
     | Yes _ ->
       User_error.raise
         [ Pp.textf
             "Another instance of dune%s has locked the _build directory. Refusing to \
              start a new watch server until no other instances of dune are running."
             (match lock_held_by with
              | Unknown -> ""
              | Pid_from_lockfile pid -> sprintf " (pid: %d)" pid)
         ]
     | No ->
       let prog, args, env =
         Scheduler_setup.no_build_no_rpc ~config
         @@ fun () ->
         prepare_exec_via_rpc_server
           ~common
           ~config
           ~prog
           ~args
           ~no_rebuild
           builder
           lock_held_by
       in
       Util.restore_cwd_and_execve (Common.root common) prog args env)
  | Ok () -> exec_building_directly ~common ~config ~context ~prog ~args ~no_rebuild
;;

let command = Cmd.v info term
