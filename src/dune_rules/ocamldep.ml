open Import

let parse_module_names ~dir ~(unit : Module.t) ~modules words =
  let names = List.map words ~f:Module_name.of_checked_string in
  match Modules.With_vlib.find_deps modules ~of_:unit names with
  | Ok modules -> modules
  | Error (`Parent_cycle m) ->
    User_error.raise
      [ Pp.textf
          "Module %s in directory %s depends on %s."
          (Module_name.to_string (Module.name unit))
          (Path.to_string_maybe_quoted (Path.build dir))
          (Module_name.to_string m)
      ; Pp.textf "This doesn't make sense to me."
      ; Pp.nop
      ; Pp.textf
          "%s is the main module of the library and is the only module exposed outside \
           of the library. Consequently, it should be the one depending on all the other \
           modules in the library."
          (Module_name.to_string m)
      ]
;;

let invalid_ocamldep_output file lines =
  User_error.raise
    [ Pp.textf
        "ocamldep returned unexpected output for %s:"
        (Path.to_string_maybe_quoted file)
    ; Pp.vbox
        (Pp.concat_map lines ~sep:Pp.cut ~f:(fun line ->
           Pp.seq (Pp.verbatim "> ") (Pp.verbatim line)))
    ]
;;

let parse_deps_exn ~file lines =
  match lines with
  | [] | _ :: _ :: _ -> invalid_ocamldep_output file lines
  | [ line ] ->
    (match String.lsplit2 line ~on:':' with
     | None -> invalid_ocamldep_output file lines
     | Some (basename, deps) ->
       let basename = Filename.basename basename in
       if basename <> (Path.basename file |> Filename.to_string)
       then invalid_ocamldep_output file lines;
       String.extract_blank_separated_words deps)
;;

let ocamldep_action ~sandbox ~sctx ~dir ~ml_kind unit =
  let context = Super_context.context sctx in
  let flags, sandbox, forbid_action_runner =
    match Module.pp_flags unit with
    | None -> Action_builder.return [], sandbox, true
    | Some (flags, sandbox) -> flags, sandbox, false
  in
  let action =
    let open Action_builder.O in
    let* { Ocaml_toolchain.ocamldep; version; _ } =
      Action_builder.of_memo (Context.ocaml context)
    in
    let source = Option.value_exn (Module.source unit ~ml_kind) in
    let env =
      (* CR-someday rgrinberg: consider getting rid of this *)
      Memo.O.(Super_context.env_node sctx ~dir >>= Env_node.external_env)
      |> Action_builder.of_memo
      >>= Ocaml_runtime_env.toolchain sctx ~dir
    in
    let source = Module.File.path source
    and strict_supported = Ocaml.Version.supports_ocamldep_strict version in
    Command.run'
      ~dir:(Path.build (Context.build_dir context))
      ~sandbox
      ~env
        (* If -strict is not supported, we add a Cat after ocamldep, which
           triggers the same bug as
           https://github.com/ocaml/dune/pull/17273. Until fixed, forbid the
           action runner. *)
      ~forbid_action_runner:(forbid_action_runner || not strict_supported)
      ocamldep
      [ A "-modules"
      ; (if strict_supported then A "-strict" else Command.Args.empty)
      ; Command.Args.dyn flags
      ; Command.Ml_kind.flag ml_kind
      ; Dep source
      ; Command.Args.hidden_deps_dyn (Context.compiler_dep context)
      ]
    |> Action_builder.map ~f:(fun action ->
      if strict_supported
      then action
      else
        (* Without [-strict], ocamldep prints nothing and succeeds when
           [source] is missing, for instance when it was deleted during the
           build. Fail in that case, so that the empty output is not cached. *)
        Action.Full.map action ~f:(fun action ->
          Action.Progn [ action; Action.Ignore (Stdout, Action.Cat [ source ]) ]))
  in
  Rule.Anonymous_action.make ~loc:Loc.none ~dir action
;;

let read_immediate_deps_words ~sandbox ~sctx ~obj_dir ~ml_kind unit =
  match Module.source ~ml_kind unit with
  | None -> Action_builder.return None
  | Some source ->
    let dir = Obj_dir.dir obj_dir in
    let source_path = Module.File.path source in
    ocamldep_action ~sandbox ~sctx ~dir ~ml_kind unit
    |> Build_system.execute_action_stdout
    |> Memo.map ~f:(fun output ->
      Some (String.split_lines output |> parse_deps_exn ~file:source_path))
    |> Action_builder.of_memo
;;

let read_immediate_deps_of ~sandbox ~sctx ~obj_dir ~modules ~ml_kind unit =
  let open Action_builder.O in
  let+ words = read_immediate_deps_words ~sandbox ~sctx ~obj_dir ~ml_kind unit in
  match words with
  | None -> []
  | Some words ->
    let dir = Obj_dir.dir obj_dir in
    parse_module_names ~dir ~unit ~modules words
    |> List.append (Modules.With_vlib.implicit_deps modules ~of_:unit)
;;

(* Returns raw module names without resolving against the stanza's module set.
   Preserves references to external libraries, which [parse_module_names] would
   discard. Used for per-module inter-library dependency filtering (#4572). *)
let read_immediate_deps_raw_of ~sandbox ~sctx ~obj_dir ~ml_kind unit =
  let open Action_builder.O in
  let+ words = read_immediate_deps_words ~sandbox ~sctx ~obj_dir ~ml_kind unit in
  match words with
  | None -> Module_name.Set.empty
  | Some words -> Module_name.Set.of_list_map words ~f:Module_name.of_checked_string
;;
