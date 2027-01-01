open Import
module Utop = Dune_rules.Utop

let doc = "Load library in utop."

let man =
  [ `S "DESCRIPTION"
  ; `P {|$(b,dune utop DIR) build and run utop toplevel with libraries defined in DIR|}
  ; `Blocks Common.help_secs
  ]
;;

let man_xrefs = [ `Cmd "top" ]
let info = Cmd.info "utop" ~man_xrefs ~doc ~man

let term =
  let+ builder = Common.Builder.term
  (* CR-someday Alizter: document this option *)
  and+ dir = Arg.(value & pos 0 string "" & Arg.info [] ~docv:"DIR" ~doc:None)
  and+ ctx_name =
    Common.context_arg ~doc:(Some {|Select context where to build/run utop.|})
  (* CR-someday Alizter: document this option *)
  and+ args = Arg.(value & pos_right 0 string [] (Arg.info [] ~docv:"ARGS" ~doc:None)) in
  let common, config = Common.init builder in
  let root = Common.root common in
  let dir = Workspace_root.source_path root dir in
  if not (Fpath.is_directory (Path.Source.to_string dir))
  then
    User_error.raise
      [ Pp.textf "cannot find directory: %s" (Path.Source.to_string_maybe_quoted dir) ];
  let env, utop_path =
    Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
      Build_system.run_exn (fun () ->
        let open Memo.O in
        let* sctx = Util.setup () >>| Dune_rules.Main.find_scontext_exn ~name:ctx_name in
        let context = Super_context.context sctx in
        let build_dir = Path.Build.append_source (Context.build_dir context) dir in
        let utop_target_path filename =
          Path.build (Path.Build.relative build_dir filename)
        in
        let utop_exe = utop_target_path Utop.utop_exe in
        let* dev_tool_context = Context.dev_tool_context context in
        let* use_dev_tool = Dune_rules.Lock_dir.use_dev_tool dev_tool_context Utop
        and* lock_dir_active = Dune_rules.Lock_dir.lock_dir_active dev_tool_context in
        let* () =
          if lock_dir_active && not use_dev_tool
          then
            let+ group, _ =
              Dune_rules.Lock_dir.tool_of_executable (Dune_pkg.Dev_tool.exe_name Utop)
            in
            User_error.raise
              [ Pp.textf
                  "The utop dev tool cannot be used in context %S."
                  (Context_name.to_string ctx_name)
              ; Pp.textf
                  "Its tool group %S inherits another context, and a dev tool can only \
                   be used in the context its tool group inherits."
                  (Dune_pkg.Tool_name.to_string (Workspace.Tool_group.name group))
              ]
          else Memo.return ()
        in
        Build_system.file_exists utop_exe
        >>= function
        | false ->
          User_error.raise
            [ Pp.textf
                "no library is defined in %s"
                (Path.Source.to_string_maybe_quoted dir)
            ]
        | true ->
          let* () = Build_system.build_file utop_exe in
          let* findlib_conf =
            if use_dev_tool
            then (
              let path = utop_target_path Utop.utop_findlib_conf in
              let+ () = Build_system.build_file path in
              Some path)
            else Memo.return None
          in
          let+ env =
            let* requires = Utop.requires_under_dir sctx ~dir:build_dir in
            let+ requires = Resolve.read_memo requires
            and+ lib_config =
              let+ ocaml = Context.ocaml context in
              ocaml.lib_config
            and+ env = Super_context.context_env_by_dir ~dir:build_dir sctx in
            Dune_rules.Lib_flags.L.toplevel_ld_paths requires lib_config
            |> Path.Set.fold
                 ~f:(fun dir env ->
                   Env_path.cons ~var:Root.Ocaml.Env.caml_ld_library_path env ~dir)
                 ~init:env
          in
          let env =
            match findlib_conf with
            | None -> env
            | Some path ->
              (* Point findlib at the dev tool's locked dependencies. *)
              Env.add env ~var:Env.Var._OCAMLFIND_CONF ~value:(Path.to_string path)
          in
          env, Path.to_string utop_exe))
  in
  Util.restore_cwd_and_execve root utop_path args env
;;

let command = Cmd.v info term
