open Import
open Memo.O

let formatter_diff_action =
  let dep_on_alias_action alias ~loc action =
    let anon = Rule.Anonymous_action.make ~loc ~dir:(Alias.dir alias) action in
    Build_system.dep_on_alias_definition (Rules.Dir_rules.Alias_spec.Action anon)
  in
  let formatter_stdout sctx ~loc alias action =
    Super_context.execute_action_stdout sctx ~loc ~dir:(Alias.dir alias) action
    |> Action_builder.of_memo
  in
  fun sctx ~loc alias ~input formatter ->
    let open Action_builder.O in
    let action =
      let+ formatter = formatter_stdout sctx ~loc alias formatter
      and+ () = Action_builder.path (Path.build input) in
      Action.chdir
        (Path.Build.parent_exn input)
        (let output = Path.Build.extend_basename input ~suffix:Filename.corrected in
         Action.progn
           [ Action.write_file output formatter; Action.diff (Path.build input) output ])
      |> Action.Full.make
      |> Action.Full.add_sandbox Sandbox_config.needs_sandboxing
    in
    dep_on_alias_action alias ~loc action
;;

module Ocamlformat = struct
  let action_when_ocamlformat_is_locked ~input kind =
    let open Action_builder.O in
    let dir = Path.Build.parent_exn input in
    let action =
      let* path = Action_builder.of_memo (Pkg_dev_tool.exe_path Ocamlformat) in
      let path = Path.build path in
      (* This ensures that ocamlformat is installed as a dev tool before
         running it. *)
      let+ () = Action_builder.path path
      (* Declare the dependency on the input file so changes to the input file
         trigger ocamlformat to run again on the updated file. *)
      and+ () = Action_builder.path (Path.build input) in
      Action.chdir
        dir
        (Action.run
           (Ok path)
           [ Format_generated.ocamlformat_flag kind
           ; Path.Build.basename input |> Filename.to_string
           ])
      |> Action.Full.make
    in
    (* Re-run OCamlFormat when its configuration changes. *)
    Format_generated.ocamlformat_config_deps ~dir
    >>> action
    >>| Action.Full.add_sandbox Sandbox_config.needs_sandboxing
  ;;

  let action_when_ocamlformat_isn't_locked ~input kind =
    let open Action_builder.O in
    let module S = String_with_vars in
    let+ () =
      Format_generated.ocamlformat_config_deps ~dir:(Path.Build.parent_exn input)
    in
    Dune_lang.Action.chdir
      (S.make_pform Loc.none (Var Workspace_root))
      (Dune_lang.Action.run
         (S.make_text Loc.none (Pkg_dev_tool.exe_name Ocamlformat))
         [ S.make_text Loc.none (Format_generated.ocamlformat_flag kind)
         ; S.make_pform Loc.none (Var Input_file)
         ])
  ;;
end

let format_action format ~ocamlformat_is_locked ~input ~expander kind =
  let open Action_builder.O in
  match (format : Dialect.Format.t) with
  | Ocamlformat when ocamlformat_is_locked ->
    let+ build = Ocamlformat.action_when_ocamlformat_is_locked ~input kind
    and+ env = Action_builder.of_memo (Pkg_rules.dev_tool_env Ocamlformat) in
    Action.Full.add_env env build
  | _ ->
    assert (not ocamlformat_is_locked);
    let* expander = Action_builder.of_memo expander
    and* loc, action =
      match format with
      | Action (loc, action) -> Action_builder.return (loc, action)
      | Ocamlformat ->
        let+ action = Ocamlformat.action_when_ocamlformat_isn't_locked ~input kind in
        Loc.none, action
    in
    Pp_spec_rules.action_for_pp
      ~sandbox:Sandbox_config.default
      ~loc
      ~expander
      ~action
      ~src:input
;;

let uses_ocamlformat_in ~context dir =
  Source_tree.find_dir dir
  >>= function
  | None -> Memo.return false
  | Some source_dir ->
    let rec loop source_dir =
      let path = Source_tree.Dir.path source_dir in
      let* here =
        let+ config =
          Format_generated.format_config
            ~dir:(Path.Build.append_source (Context_name.build_dir context) path)
        in
        if Format_config.is_empty config
        then false
        else (
          let dialects = Dune_project.dialects (Source_tree.Dir.project source_dir) in
          Source_tree.Dir.filenames source_dir
          |> Filename.Array.Set.to_list
          |> List.exists ~f:(fun file ->
            match
              Format_generated.dialect_formatter
                config
                ~dialects
                (Path.source (Path.Source.relative_fname path file))
            with
            | Some (_, Ocamlformat) -> true
            | Some (_, Action _) | None -> false))
      in
      if here
      then Memo.return true
      else
        Source_tree.Dir.sub_dirs source_dir
        |> Filename.Array.Map.to_list_map ~f:(fun _ sub_dir -> sub_dir)
        |> Memo.List.exists ~f:(fun sub_dir ->
          Source_tree.Dir.sub_dir_as_t sub_dir >>= loop)
    in
    loop source_dir
;;

let uses_ocamlformat dir =
  Per_context.list ()
  >>= Memo.List.exists ~f:(fun context ->
    let* enabled = Lock_dir.dev_tools_enabled context in
    if enabled then uses_ocamlformat_in ~context dir else Memo.return false)
;;

let setup_source_file
      sctx
      (config : Format_config.t)
      ~dialects
      ~ocamlformat_is_locked
      ~expander
      ~dir
      alias
      file
  =
  match Format_generated.dialect_formatter config ~dialects (Path.source file) with
  | None -> Action_builder.return ()
  | Some (kind, format) ->
    let loc = Loc.in_file (Path.source file) in
    let input = Path.Build.relative_fname dir (Path.Source.basename file) in
    let open Action_builder.O in
    Action_builder.of_memo (Load_rules.get_rule input)
    >>= (function
     | Some { mode = Promote _ | Ignore_source_files; _ } ->
       (* The file is generated by a rule, so formatting it would run that rule. *)
       Action_builder.return ()
     | Some _ | None ->
       format_action format ~ocamlformat_is_locked ~input ~expander kind
       |> formatter_diff_action sctx ~loc alias ~input)
;;

let setup_dune_files =
  let setup_dune_file sctx ~version ~dir alias path =
    let input_build = Path.Build.relative_fname dir (Path.Source.basename path) in
    let build =
      let input = Path.build input_build in
      let open Action_builder.O in
      let+ () = Action_builder.path input in
      Action.Full.make (Format_dune_file.action_stdout ~version input)
    in
    formatter_diff_action
      sctx
      ~loc:(Loc.in_file (Path.source path))
      alias
      ~input:input_build
      build
  in
  fun sctx (config : Format_config.t) ~version ~dir alias source_dir ->
    match Format_config.includes config Dune with
    | false -> Action_builder.return ()
    | true ->
      (match Source_tree.Dir.dune_file source_dir with
       | None -> Action_builder.return ()
       | Some dune_file ->
         (match Source.Dune_file.path dune_file with
          | None -> Action_builder.return ()
          | Some path -> setup_dune_file sctx ~version ~dir alias path))
;;

let setup_source_files
      sctx
      config
      ~dialects
      ~ocamlformat_is_locked
      ~expander
      ~dir
      alias
      source_dir
  =
  Source_tree.Dir.filenames source_dir
  |> Filename.Array.Set.to_list_map ~f:(fun file ->
    Path.Source.relative_fname (Source_tree.Dir.path source_dir) file
    |> setup_source_file sctx config ~dialects ~ocamlformat_is_locked ~expander ~dir alias)
  |> Action_builder.all_unit
;;

let gen_format_alias sctx (config : Format_config.t) ~version ~dialects ~expander ~dir =
  let open Action_builder.O in
  Action_builder.of_memo (Source_tree.find_dir (Path.Build.drop_build_context_exn dir))
  >>= function
  | None -> Action_builder.return ()
  | Some source_dir ->
    let* ocamlformat_is_locked =
      Action_builder.of_memo (Format_generated.ocamlformat_dev_tool_lock_dir_exists ())
    in
    let alias = Alias.make Alias0.fmt ~dir in
    let+ () =
      setup_source_files
        sctx
        config
        ~dialects
        ~ocamlformat_is_locked
        ~expander
        ~dir
        alias
        source_dir
    and+ () = setup_dune_files sctx config ~version ~dir alias source_dir in
    ()
;;

let with_config ~dir f =
  let* config = Format_generated.format_config ~dir in
  if Format_config.is_empty config
  then
    (* CR-someday rgrinberg: this [is_empty] check is weird. We should use [None]
       to represent that no settings have been set. *)
    Memo.return ()
  else f config
;;

let setup_alias sctx ~dir =
  with_config ~dir (fun config ->
    (* Keep formatter discovery behind the alias dependency. Loading a directory
       should not enumerate format inputs unless @fmt is built. *)
    let format =
      let open Action_builder.O in
      let expander = Super_context.expander sctx ~dir in
      let* project = Action_builder.of_memo (Dune_load.find_project ~dir) in
      let dialects = Dune_project.dialects project in
      let version = Dune_project.dune_version project in
      gen_format_alias sctx config ~version ~dialects ~expander ~dir
    in
    Rules.Produce.Alias.add_deps (Alias.make Alias0.fmt ~dir) format)
;;
