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

let tool_group_binary sctx ~prog =
  let open Memo.O in
  let context = Super_context.context sctx |> Context.name in
  let* workspace = Workspace.workspace () in
  let* binaries =
    List.filter workspace.tool_groups ~f:(fun group ->
      Workspace.Tool_group.usable_from group context)
    |> Memo.List.filter_map ~f:(fun (group : Workspace.Tool_group.t) ->
      let name = Workspace.Tool_group.name group in
      match group.lock_dir with
      | Lock_dir _ ->
        Dune_engine.Fs_memo.dir_exists
          (Path.Outside_build_dir.External
             (Dune_rules.Lock_dir.tool_external_lock_dir name))
        >>= (function
         | false -> Memo.return None
         | true ->
           let+ binaries =
             Dune_rules.Lock_dir.tool_group_tools group
             >>= fun packages -> Dune_rules.Pkg_rules.tool_binaries name ~packages
           in
           Filename.Map.find binaries (Filename.of_string_exn prog)
           |> Option.map ~f:(fun path -> name, path, Env.empty))
      | Inherit _ ->
        Dune_rules.Lock_dir.tool_group_status group
        >>= (function
         | `Unlocked -> Memo.return None
         | `Stale parent ->
           let name = Dune_pkg.Tool_name.to_string name in
           User_warning.emit
             ~loc:group.loc
             ~hints:[ Pp.textf "Run 'dune tools lock %s'" name ]
             [ Pp.textf
                 "Skipping tool group %S: its lock directory is out of date, the \
                  packages of context %S have changed since it was locked."
                 name
                 (Context_name.to_string parent)
             ];
           Memo.return None
         | `Valid _ ->
           Dune_rules.Pkg_rules.tool_group_binaries context group
           >>= fun binaries ->
           (match Filename.Map.find binaries (Filename.of_string_exn prog) with
            | None -> Memo.return None
            | Some path ->
              let+ env = Dune_rules.Pkg_rules.tool_group_env context group in
              Some (name, path, env))))
  in
  match binaries with
  | [] -> Memo.return None
  | [ (_, path, env) ] -> Memo.return (Some (path, env))
  | _ :: _ :: _ ->
    User_error.raise
      [ Pp.textf
          "Program %S is provided by several tool groups: %s."
          prog
          (List.map binaries ~f:(fun (name, _, _) -> Dune_pkg.Tool_name.to_string name)
           |> String.concat ~sep:", ")
      ]
;;

let dir_of_context common sctx =
  let context = Dune_rules.Super_context.context sctx in
  Path.Build.relative (Context.build_dir context) (Common.prefix_target common "")
;;

let get_path_and_env common sctx ~prog =
  if
    String.equal (Filename.basename prog) Filename.current_dir_name
    || String.equal (Filename.basename prog) Filename.parent_dir_name
  then not_found ~hints:[] ~prog;
  let open Memo.O in
  let dir = dir_of_context common sctx in
  match Filename.analyze_program_name prog with
  | In_path ->
    Super_context.resolve_program_memo sctx ~dir ~loc:None prog
    >>= (function
     | Ok p when Path.is_in_build_dir p -> Memo.return (p, Env.empty)
     | resolved ->
       tool_group_binary sctx ~prog
       >>= (function
        | Some tool -> Memo.return tool
        | None ->
          (match resolved with
           | Ok p -> Memo.return (p, Env.empty)
           | Error (_ : Action.Prog.Not_found.t) -> not_found_with_suggestions ~dir ~prog)))
  | Relative_to_current_dir ->
    let path = Path.relative_to_source_in_build_or_external ~dir prog in
    Build_system.file_exists path
    >>= (function
     | true -> Memo.return (path, Env.empty)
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
      Build_system.file_exists path
      >>= (function
       | true -> Memo.return (path, Env.empty)
       | false -> not_found_with_suggestions ~dir ~prog)
;;

let get_path common sctx ~prog =
  let open Memo.O in
  let+ path, (_ : Env.t) = get_path_and_env common sctx ~prog in
  path
;;

let get_path_and_build_if_necessary common sctx ~no_rebuild ~prog =
  let open Memo.O in
  let* path, env = get_path_and_env common sctx ~prog in
  match Filename.analyze_program_name prog with
  | In_path | Relative_to_current_dir ->
    let+ path = build_prog ~no_rebuild ~prog path in
    path, env
  | Absolute -> Memo.return (path, env)
;;

let step ~prog ~args ~common ~no_rebuild ~context ~on_exit () =
  let open Memo.O in
  let* sctx = Super_context.find_exn context in
  let* path, tool_env =
    let* prog = Cmd_arg.expand ~root:(Common.root common) ~sctx prog in
    get_path_and_build_if_necessary common sctx ~no_rebuild ~prog
  and* args =
    Memo.parallel_map args ~f:(Cmd_arg.expand ~root:(Common.root common) ~sctx)
  in
  let dir = dir_of_context common sctx in
  let* env = Super_context.context_env_by_dir ~dir sctx in
  let env = extend_with_staging_env context env in
  let env = Install.Roots.extend_env_concat_path_vars env tool_env in
  Memo.of_non_reproducible_fiber
  @@ Dune_engine.Process.run_inherit_std_in_out
       ~dir:(Path.of_string Fpath.initial_cwd)
       ~env
       path
       args
  >>| function
  | 0 -> ()
  | exit_code -> on_exit exit_code
;;

(* Similar to [get_path_and_build_if_necessary] but doesn't require the build
   system (ie. it sequences with [Fiber] rather than with [Memo]) and builds
   targets via an RPC server. Some functionality is not available but it can be
   run concurrently while a second Dune process holds the global build
   directory lock.

   Returns the absolute path to the executable. *)
let build_prog_via_rpc_if_necessary ~dir ~config ~no_rebuild builder lock_held_by prog =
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
       case dune will only resolve the executable's name within $PATH.
       Because this behaviour is different from the default, print a warning
       so users are hopefully less surprised.
    *)
    User_warning.emit
      [ Pp.textf
          "As this is not the main instance of Dune it is unable to locate the \
           executable %S within this project. Dune will attempt to resolve the \
           executable's name within your PATH only."
          prog
      ];
    let path = Env_path.path Env.initial in
    (match Bin.which ~path prog with
     | None -> not_found ~hints:[] ~prog
     | Some prog_path -> Fiber.return (Path.to_absolute_filename prog_path))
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

type prepared_exec =
  { prog : string
  ; args : string list
  ; env : Env.t
  }

let run_prepared_exec { prog; args; env } ~(root : Workspace_root.t) =
  Util.restore_cwd_and_execve root prog args env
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
  let context = Common.x common |> Option.value ~default:Context_name.default in
  let args = List.map args ~f:ensure_terminal in
  let+ prog =
    let prog = ensure_terminal prog in
    let dir =
      Path.Build.relative
        (Context_name.build_dir context)
        (Common.prefix_target common "")
    in
    build_prog_via_rpc_if_necessary ~dir ~config ~no_rebuild builder lock_held_by prog
  in
  let env = extend_with_staging_env context Env.initial in
  { prog; args; env }
;;

let exec_building_directly ~common ~config ~context ~prog ~args ~no_rebuild =
  match Common.watch common with
  | Yes Passive ->
    User_error.raise [ Pp.textf "passive watch mode is unsupported by exec" ]
  | Yes Eager ->
    Scheduler_setup.go_with_rpc_server_and_file_watcher ~common ~config
    @@ fun () ->
    let on_exit = Console.printf "Program exited with code [%d]" in
    let sticky_goal =
      Some
        (Action_builder.of_memo
           (Memo.of_thunk (fun () ->
              Console.maybe_clear_screen ~details_hum:[];
              step ~prog ~args ~common ~no_rebuild ~context ~on_exit ())))
    in
    let build_loop = Common.build_loop common in
    Dune_engine.Build_loop.run build_loop (fun () ->
      Dune_engine.Build_loop.poll
        build_loop
        ~action_runner:(Common.action_runner common)
        ~sticky_goal)
  | No ->
    let prepared_exec =
      Scheduler_setup.go_with_rpc_server ~common ~config
      @@ fun () ->
      Build_system.run_exn (fun () ->
        let open Memo.O in
        let* setup = Util.setup () in
        let sctx = Dune_rules.Main.find_scontext_exn setup ~name:context in
        let dir = dir_of_context common sctx in
        let* env = Super_context.context_env_by_dir ~dir sctx
        and* path, tool_env =
          let* prog = Cmd_arg.expand ~root:(Common.root common) ~sctx prog in
          get_path_and_build_if_necessary common sctx ~no_rebuild ~prog
        and* args =
          Memo.parallel_map ~f:(Cmd_arg.expand ~root:(Common.root common) ~sctx) args
        in
        let env = extend_with_staging_env context env in
        let env = Install.Roots.extend_env_concat_path_vars env tool_env in
        Memo.return { prog = Path.to_string path; args; env })
    in
    run_prepared_exec prepared_exec ~root:(Common.root common)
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
       let prepared_exec =
         Scheduler_setup.go_without_rpc_server ~common ~config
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
       run_prepared_exec prepared_exec ~root:(Common.root common))
  | Ok () -> exec_building_directly ~common ~config ~context ~prog ~args ~no_rebuild
;;

let command = Cmd.v info term
