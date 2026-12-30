open Import
open Memo.O

module Alias_rules = struct
  let check_empty ~loc ~dir alias =
    match Alias.Name.compare (Alias.name alias) Alias0.empty with
    | Lt | Gt -> Memo.return ()
    | Eq ->
      let* project = Dune_file.find_project ~dir in
      if Dune_project.dune_version project >= (3, 20)
      then
        User_error.raise
          ~loc
          [ Pp.text "User-defined rules cannot be added to the 'empty' alias" ]
      else Memo.return ()
  ;;

  let add sctx ~aliases ~loc build =
    match aliases with
    | [] -> Code_error.raise "Alias_rules.add: empty list of aliases" []
    | representative :: _ ->
      let dir = Alias.dir representative in
      Memo.parallel_iter aliases ~f:(fun alias ->
        check_empty ~loc ~dir:(Alias.dir alias) alias)
      >>> Super_context.add_alias_action sctx aliases ~dir ~loc build
  ;;

  let add_empty sctx ~loc ~aliases =
    let action = Action_builder.return (Action.Full.make Action.empty) in
    add sctx ~loc ~aliases action
  ;;
end

let check_filename =
  let not_in_dir ~kind ~error_loc s =
    User_error.raise
      ~loc:error_loc
      [ (match kind with
         | Targets_spec.Kind.File ->
           Pp.textf "%S does not denote a file in the current directory." s
         | Directory -> Pp.textf "Directory targets must have exactly one path component.")
      ]
  in
  fun ~kind ~error_loc ~dir -> function
    | Value.String ("." | "..") ->
      User_error.raise ~loc:error_loc [ Pp.text "'.' and '..' are not valid targets" ]
    | (String _ | Jobs _) as value ->
      let s = Value.to_string value ~dir:(Path.build dir) in
      if Filename.dirname s <> Filename.current_dir_name
      then not_in_dir ~kind ~error_loc s;
      Path.Build.relative ~error_loc dir s
    | Path p ->
      (match Option.equal Path.equal (Path.parent p) (Some (Path.build dir)) with
       | true -> Path.as_in_build_dir_exn p
       | false -> not_in_dir ~kind ~error_loc (Path.to_string p))
    | Dir p -> not_in_dir ~kind ~error_loc (Path.to_string p)
;;

type rule_kind =
  | Aliases_only of Alias.Name.t list
  | Aliases_with_targets of Alias.Name.t list * Path.Build.t
  | No_alias

let rule_kind ~(rule : Rule_conf.t) ~(action : _ Action_builder.With_targets.t) =
  match rule.aliases with
  | [] -> No_alias
  | aliases ->
    (match Targets.head action.targets with
     | None -> Aliases_only aliases
     | Some target -> Aliases_with_targets (aliases, target))
;;

let interpret_and_add_locks ~expander locks action =
  let open Action_builder.O in
  Expander.expand_locks expander locks
  >>= function
  | [] -> action
  | locks -> Action_builder.map action ~f:(Action.Full.add_locks locks)
;;

let interpret_and_add_job_slots sctx ~expander job_slots action =
  match job_slots with
  | None -> action
  | Some { Rule_conf.Job_slots.deps; action = loc, job_slots } ->
    let dir = Expander.dir expander in
    let job_slots =
      let open Memo.O in
      let jobs = !Clflags.concurrency in
      let var = Env.Var.of_string "DUNE_JOBS" in
      let action =
        let open Action_builder.O in
        let+ () = Action_builder.env_var var
        and+ action =
          Action_unexpanded.expand_no_targets
            job_slots
            Sandbox_config.needs_sandboxing
            ~loc
            ~chdir:dir
            ~deps
            ~expander
            ~what:"job_slots commands"
        in
        if Action.is_dynamic action.action
        then User_error.raise ~loc [ Pp.text "job_slots cannot use dynamic-run." ];
        Action.Full.add_env (Env.add Env.empty ~var ~value:(Int.to_string jobs)) action
      in
      let+ stdout = Super_context.execute_action_stdout sctx ~loc ~dir action in
      let stdout = String.trim stdout in
      match Int.of_string stdout with
      | Some n when n > 0 -> min n jobs
      | Some _ | None ->
        User_error.raise
          ~loc
          [ Pp.textf
              "The job_slots command must print a positive integer, but it printed %S."
              stdout
          ]
    in
    Action_builder.map action ~f:(Action.Full.add_job_slots job_slots)
;;

let add_user_rule
      sctx
      ~dir
      ~(rule : Rule_conf.t)
      ~(action : Action.Full.t Action_builder.With_targets.t)
      ~expander
  =
  let action =
    let build =
      interpret_and_add_locks ~expander rule.locks action.build
      |> interpret_and_add_job_slots sctx ~expander rule.job_slots
    in
    { action with Action_builder.With_targets.build }
  in
  let* mode = Rule_mode_expand.expand_path ~expander ~dir rule.mode in
  Super_context.add_rule_get_targets sctx ~dir ~mode ~loc:rule.loc action
;;

let dep_uses_patch_back_source_tree (d : Dep_conf.t) =
  match d with
  | Sandbox_config config ->
    Dep_conf.Sandbox_config.fold config ~init:false ~f:(fun mode acc ->
      acc
      ||
      match mode with
      | `Patch_back_source_tree -> true
      | `None | `Always | `Preserve_file_kind -> false)
  | _ -> false
;;

let rule_uses_patch_back_source_tree (rule : Rule_conf.t) =
  (* CR-someday rgrinberg: early exit from fold *)
  Bindings.fold rule.deps ~init:false ~f:(fun one acc ->
    acc
    ||
    match one with
    | Unnamed dep -> dep_uses_patch_back_source_tree dep
    | Named (_, deps) -> List.exists deps ~f:dep_uses_patch_back_source_tree)
;;

let validate_corrections ~(rule : Rule_conf.t) =
  match rule.corrections with
  | None -> ()
  | Some Ignore -> ()
  | Some Produce ->
    if rule_uses_patch_back_source_tree rule
    then
      User_error.raise
        ~loc:rule.loc
        [ Pp.text
            "Only (corrections ignore) is allowed on rules using patch-back-source-tree \
             sandboxing."
        ]
;;

let add_corrections ~(rule : Rule_conf.t) action =
  match rule.corrections with
  | None -> action
  | Some Ignore -> Action.Full.add_corrections Ignore action
  | Some Produce ->
    action
    |> Action.Full.add_sandbox Sandbox_config.needs_sandboxing
    |> Action.Full.add_corrections Produce
;;

let user_rule sctx ~dir ~expander (rule : Rule_conf.t) =
  Expander.eval_blang expander rule.enabled_if
  >>= function
  | false ->
    let+ () =
      Memo.parallel_iter rule.aliases ~f:(fun alias ->
        let alias = Alias.make ~dir alias in
        Alias_rules.add_empty sctx ~loc:rule.loc ~aliases:[ alias ])
    in
    None
  | true ->
    let* targets =
      match rule.targets with
      | Infer -> Memo.return Targets_spec.Infer
      | Static { targets; multiplicity } ->
        let+ targets =
          Memo.List.concat_map targets ~f:(fun (target, kind) ->
            (match multiplicity with
             | One ->
               Expander.No_deps.expand expander ~mode:Single target >>| List.singleton
             | Multiple -> Expander.No_deps.expand expander ~mode:Many target)
            >>|
            let error_loc = String_with_vars.loc target in
            List.map ~f:(fun value -> check_filename ~kind ~dir ~error_loc value, kind))
        in
        Targets_spec.Static { multiplicity; targets }
    in
    let sandbox =
      if
        rule_uses_patch_back_source_tree rule
        || Dune_project.dune_version (Expander.project expander) >= (3, 23)
      then Sandbox_config.needs_sandboxing
      else Sandbox_config.no_special_requirements
    in
    let () = validate_corrections ~rule in
    let* action =
      let chdir = Expander.dir expander in
      Action_unexpanded.expand_with_formatted_diffs
        sctx
        (snd rule.action)
        sandbox
        ~loc:(fst rule.action)
        ~chdir
        ~expander
        ~deps:rule.deps
        ~targets
        ~targets_dir:dir
    in
    let action = Action_builder.With_targets.map action ~f:(add_corrections ~rule) in
    let add_rule () =
      let+ targets = add_user_rule sctx ~dir ~rule ~action ~expander in
      Some targets
    in
    (match rule_kind ~rule ~action with
     | No_alias -> add_rule ()
     | Aliases_with_targets (aliases, alias_target) ->
       let+ () =
         Memo.parallel_iter aliases ~f:(fun alias ->
           let loc =
             (* standard aliases don't have a loc *)
             match Alias0.is_standard alias with
             | true -> Loc.none
             | false -> rule.loc
           in
           let alias = Alias.make ~dir alias in
           Rules.Produce.Alias.add_deps
             alias
             ~loc
             (Action_builder.path (Path.build alias_target)))
       and+ result = add_rule () in
       result
     | Aliases_only aliases ->
       let+ () =
         match List.map ~f:(Alias.make ~dir) aliases with
         | [] -> Code_error.raise "empty list of aliases" []
         | aliases ->
           interpret_and_add_locks ~expander rule.locks action.build
           |> interpret_and_add_job_slots sctx ~expander rule.job_slots
           |> Alias_rules.add sctx ~aliases ~loc:rule.loc
       in
       None)
;;

(* A workspace directory resolves a relative glob as a workspace path, which
   may leave the workspace. A mounted package has no workspace path: its glob
   is resolved inside the package and cannot leave it. *)
let copy_files_relative_glob ~dir ~loc src_glob =
  let local = Dune_project.dir_in_context dir in
  match Dune_load.package_of_dir_in_context local with
  | None ->
    Path.relative (Path.source (Path.Source.of_local local)) src_glob ~error_loc:loc
  | Some package ->
    (match
       Path.Local.relative_result local src_glob
       |> Result.map ~f:Dune_load.package_of_dir_in_context
     with
     | Ok (Some owner) when Package.Name.equal owner package ->
       Path.build (Path.Build.relative dir src_glob)
     | Ok _ | Error _ ->
       User_error.raise
         ~loc
         [ Pp.textf
             "%s is outside the package %s. A locked package can only copy its own files."
             (String.maybe_quoted src_glob)
             (Package.Name.to_string package)
         ])
;;

let copy_files sctx ~dir ~expander (def : Copy_files.t) =
  let loc = String_with_vars.loc def.files in
  let src_dir_path = Source_file_dir.source_location dir in
  let* glob_in_src =
    let+ src_glob = Expander.No_deps.expand_str expander def.files in
    if Filename.is_relative src_glob
    then copy_files_relative_glob ~dir ~loc src_glob
    else (
      let since = 2, 7 in
      if def.syntax_version < since
      then
        Dune_lang.Syntax.Error.since
          loc
          Stanza.syntax
          since
          ~what:(sprintf "%s is an absolute path. This" src_glob);
      Path.external_ (Path.External.of_string src_glob))
  in
  let since = 1, 3 in
  if def.syntax_version < since && not (Path.is_descendant glob_in_src ~of_:src_dir_path)
  then
    Dune_lang.Syntax.Error.since
      loc
      Stanza.syntax
      since
      ~what:
        (sprintf
           "%s is not a sub-directory of %s. This"
           (Path.to_string_maybe_quoted glob_in_src)
           (Path.to_string_maybe_quoted src_dir_path));
  let src_in_src = Path.parent_exn glob_in_src in
  let glob = Path.basename glob_in_src |> Filename.to_string |> Glob.of_string_exn loc in
  let context = Super_context.context sctx in
  let src_in_build =
    match Path.as_in_source_tree src_in_src with
    | None -> src_in_src
    | Some src_in_src ->
      Path.Build.append_source (Context.build_dir context) src_in_src |> Path.build
  in
  let* source_dir =
    match Path.as_in_build_dir src_in_build with
    | None -> Memo.return None
    | Some dir -> Source_file_dir.source_tree_dir ~dir
  in
  let* exists_or_generated =
    match src_in_src with
    | External ext -> Fs_memo.dir_exists (External ext)
    | In_source_tree _ | In_build_dir _ ->
      (match source_dir with
       | Some _ -> Memo.return true
       | None ->
         Path.as_in_build_dir_exn src_in_build |> Load_rules.is_under_directory_target)
  in
  if not exists_or_generated
  then
    User_error.raise
      ~loc
      [ Pp.textf "Cannot find directory: %s" (Path.to_string src_in_src) ];
  if Path.equal src_in_src src_dir_path
  then
    User_error.raise
      ~loc
      [ Pp.textf
          "Cannot copy files onto themselves. The format is <dir>/<glob> where <dir> is \
           not the current directory."
      ];
  (* add rules *)
  let* only_sources = Expander.eval_blang expander def.only_sources in
  let* files =
    let matching_sources = function
      | None -> Filename_set.empty ~dir:src_in_build
      | Some dir ->
        Source_tree.Dir.filenames dir
        |> Filename_set.create ~dir:src_in_build ~filter:(fun ~basename ->
          Glob.test glob (Filename.to_string basename))
    in
    match only_sources, src_in_src with
    | true, In_source_tree dir -> Source_tree.find_dir dir >>| matching_sources
    | true, In_build_dir _ -> Memo.return (matching_sources source_dir)
    | true, External _ | false, _ ->
      Build_system.eval_pred (File_selector.of_glob ~dir:src_in_build glob)
  in
  if def.syntax_version >= (3, 17) && Filename_set.is_empty files
  then User_error.raise ~loc [ Pp.textf "Does not match any files" ];
  let* mode = Rule_mode_expand.expand_path ~dir ~expander def.mode in
  (* CR-someday amokhov: We currently traverse the set [files] twice: first, to
     add the corresponding rules, and then to convert the files to [targets]. To
     do only one traversal we need [Memo.parallel_map_set]. *)
  let* () =
    Filename_set.filenames files
    |> Filename.Array.Set.to_list
    |> Memo.parallel_iter ~f:(fun basename ->
      let file_src = Path.relative_fname src_in_build basename in
      let file_dst = Path.Build.relative_fname dir basename in
      Super_context.add_rule
        sctx
        ~loc
        ~dir
        ~mode
        ((if def.add_line_directive
          then Copy_line_directive.builder context
          else Action_builder.copy)
           ~src:file_src
           ~dst:file_dst))
  in
  let targets =
    Filename.Array.Set.to_list_map (Filename_set.filenames files) ~f:(fun basename ->
      let file_dst = Path.Build.relative_fname dir basename in
      Path.build file_dst)
    |> Path.Set.of_list
  in
  let+ () =
    Memo.Option.iter def.alias ~f:(fun alias ->
      let alias = Alias.make alias ~dir in
      Alias_rules.check_empty ~loc ~dir alias
      >>> Rules.Produce.Alias.add_deps alias (Action_builder.path_set targets))
  in
  targets
;;

let copy_files sctx ~dir ~expander (def : Copy_files.t) =
  Expander.eval_blang expander def.enabled_if
  >>= function
  | true -> copy_files sctx ~dir ~expander def
  | false -> Memo.return Path.Set.empty
;;

let alias sctx ~dir ~expander (alias_conf : Alias_conf.t) =
  let alias = Alias.make ~dir alias_conf.name in
  let loc = alias_conf.loc in
  Alias_rules.check_empty ~loc ~dir alias
  >>> Expander.eval_blang expander alias_conf.enabled_if
  >>= function
  | false -> Alias_rules.add_empty sctx ~loc ~aliases:[ alias ]
  | true ->
    (match alias_conf.action with
     | None ->
       (* Sandboxing options don't make sense for deps, only for actions.
          The same applies to [action_env]: with no action attached to
          this alias, there is no command to which the bin-layout PATH
          hint could be applied. We register the deps and discard env. *)
       let action_env, _expander, _sandbox =
         Dep_conf_eval.named
           ~expander
           Sandbox_config.no_special_requirements
           alias_conf.deps
       in
       Rules.Produce.Alias.add_deps alias ~loc (Action_builder.ignore action_env)
     | Some (action_loc, action) ->
       let action =
         let chdir = Expander.dir expander in
         Action_unexpanded.expand_no_targets_with_formatted_diffs
           sctx
           action
           Sandbox_config.no_special_requirements
           ~loc:action_loc
           ~expander
           ~chdir
           ~deps:alias_conf.deps
           ~what:"aliases"
       in
       interpret_and_add_locks ~expander alias_conf.locks action
       |> Alias_rules.add sctx ~loc ~aliases:[ alias ])
;;
