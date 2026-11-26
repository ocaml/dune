open Import
open Memo.O
module Gen_rules = Build_config.Gen_rules
module Context_type = Build_config.Context_type
module Build_only_sub_dirs = Gen_rules.Build_only_sub_dirs

module Current_rule_loc = struct
  let t = Fdecl.create Dyn.opaque
  let set f = Fdecl.set t f
  let get () = Fdecl.get t ()
end

let set_current_rule_loc = Current_rule_loc.set

module Loaded = struct
  (* CR-someday amokhov: Loaded rules are relative to the directory passed to [load_dir],
     so these maps should probably be indexed by [Filename.t]s rather than [Path.t]s. We
     could add [Filename_map.t] anchored to a specific directory like [Filename_set.t]. *)
  type rules_here =
    { by_file_targets : Rule.t Path.Build.Map.t
    ; by_directory_targets : Rule.t Path.Build.Map.t
    ; source_file_copies : Path.Source.t Path.Build.Map.t
    }

  let no_rules_here =
    { by_file_targets = Path.Build.Map.empty
    ; by_directory_targets = Path.Build.Map.empty
    ; source_file_copies = Path.Build.Map.empty
    }
  ;;

  type build =
    { allowed_subdirs : Path.Unspecified.w Dir_set.t
    ; rules_here : rules_here
    ; aliases : (Loc.t * Rules.Dir_rules.Alias_spec.item) list Alias.Name.Map.t
    }

  type t =
    | Build of build
    | Under_directory_target of { directory_target_ancestor : Path.Build.t }

  let no_rules ~allowed_subdirs =
    Build { allowed_subdirs; rules_here = no_rules_here; aliases = Alias.Name.Map.empty }
  ;;

  let empty = no_rules ~allowed_subdirs:Dir_set.empty
end

module Build_directory = struct
  (* invariant: [dir = context_name / sub_dir] *)
  type t =
    { dir : Path.Build.t
    ; context_name : Context_name.t
    ; context_type : Context_type.t
    ; sub_dir : Path.Source.t
    }

  (* It's ok to only compare and hash the [dir] field because of the
     invariant. *)
  let equal a b = Path.Build.equal a.dir b.dir
  let hash t = Path.Build.hash t.dir
  let to_dyn t = Path.Build.to_dyn t.dir

  let parent t =
    Option.map (Path.Source.parent t.sub_dir) ~f:(fun sub_dir ->
      { t with dir = Path.Build.parent_exn t.dir; sub_dir })
  ;;

  let is_build_only_root { context_type; sub_dir; _ } =
    match context_type with
    | Empty -> false
    | With_sources { build_only_sub_dirs } ->
      (match Path.Source.split_first_component sub_dir with
       | Some (name, rest) when Path.Local.is_root rest ->
         Filename.Set.mem build_only_sub_dirs name
       | _ -> false)
  ;;

  let find dir =
    match Dpath.Target_dir.of_target dir with
    | Regular Root | Invalid _ -> Memo.return None
    | Anonymous_action _ ->
      User_error.raise
        [ Pp.textf
            "%s is an internal directory reserved by Dune."
            (Path.Build.to_string_maybe_quoted dir)
        ]
    | Regular (With_context (context_name, sub_dir)) ->
      let+ contexts = Memo.Lazy.force (Build_config.get ()).contexts in
      Option.map (Context_name.Map.find contexts context_name) ~f:(fun context_type ->
        { dir; context_name; context_type; sub_dir })
  ;;
end

module Target_producer = struct
  type t =
    | Rule of Rule.t
    | Source_file_copy of Path.Source.t

  let describe = function
    | Rule rule ->
      Pp.text
      @@
        (match rule.info with
        | From_dune_file loc ->
          let start = Loc.start loc in
          start.pos_fname ^ ":" ^ string_of_int start.pos_lnum
        | Internal -> "<internal location>")
    | Source_file_copy _ -> Pp.text "file present in source tree"
  ;;

  let is_source_file_copy = function
    | Source_file_copy _ -> true
    | Rule _ -> false
  ;;
end

let report_rule_src_dir_conflict dir fn (rule : Rule.t) =
  let loc =
    match rule.info with
    | From_dune_file loc -> loc
    | Internal -> Loc.in_dir (Path.drop_optional_build_context (Path.build dir))
  in
  User_error.raise
    ~loc
    [ Pp.textf
        "This rule defines a target %S whose name conflicts with a source directory in \
         the same directory."
        fn
    ]
    ~hints:
      [ Pp.textf
          "If you want Dune to generate and replace %S, add (mode promote) to the rule \
           stanza. Alternatively, you can delete %S from the source tree or change the \
           rule to generate a different target."
          fn
          fn
      ]
;;

let report_rule_conflict fn rule' rule =
  let fn = Path.build fn in
  User_error.raise
    [ Pp.textf "Multiple rules generated for %s:" (Path.to_string_maybe_quoted fn)
    ; Pp.enumerate ~f:Target_producer.describe [ rule'; rule ]
    ]
    ~hints:
      (if
         Target_producer.is_source_file_copy rule
         || Target_producer.is_source_file_copy rule'
       then
         [ Pp.textf
             "rm -f %s"
             (Path.to_string_maybe_quoted (Path.drop_optional_build_context fn))
         ]
       else [])
;;

let remove_subdir_if_stale ~dir ~subdirs_to_keep fn =
  if not (Subdir_set.mem subdirs_to_keep fn)
  then Rule_cache.Workspace_local.delete_subtree (Path.Build.relative_fname dir fn)
;;

let remove_old_artifacts
      ~dir
      ~(rules_here : Loaded.rules_here)
      ~(subdirs_to_keep : Subdir_set.t)
  =
  match Path.Untracked.readdir_unsorted_with_kinds (Path.build dir) with
  | Error _ -> ()
  | Ok files ->
    List.iter files ~f:(fun (fn, kind) ->
      let path = Path.Build.relative_fname dir fn in
      let path_is_a_target =
        Path.Build.Map.mem rules_here.by_file_targets path
        || Path.Build.Map.mem rules_here.by_directory_targets path
        || Path.Build.Map.mem rules_here.source_file_copies path
      in
      if not path_is_a_target
      then (
        match kind with
        | Unix.S_DIR -> remove_subdir_if_stale ~dir ~subdirs_to_keep fn
        | _ ->
          let () = Rule_cache.Workspace_local.remove_target path in
          Fpath.unlink_exn (Path.Build.to_string path)))
;;

(* We don't remove files in there as we don't know upfront if they are stale or
   not. *)
let remove_old_sub_dirs_in_anonymous_actions_dir ~dir ~(subdirs_to_keep : Subdir_set.t) =
  match Path.Untracked.readdir_unsorted_with_kinds (Path.build dir) with
  | Error _ -> ()
  | Ok files ->
    List.iter files ~f:(fun (fn, kind) ->
      match kind with
      | Unix.S_DIR -> remove_subdir_if_stale ~dir ~subdirs_to_keep fn
      | _ -> ())
;;

let no_rule_found ~loc fn =
  let fail () =
    User_error.raise ?loc [ Pp.textf "No rule found for %s" (Dpath.describe_target fn) ]
  in
  match Dpath.analyse_target fn with
  | Other _ -> fail ()
  | Regular (ctx, _) ->
    let+ contexts = Memo.Lazy.force (Build_config.get ()).contexts in
    if Context_name.Map.mem contexts ctx
    then fail ()
    else (
      let candidates =
        Context_name.Map.to_list_map contexts ~f:(fun name _ ->
          Context_name.to_string name)
      in
      User_error.raise
        ?loc
        [ Pp.textf
            "Trying to build %s but build context %s doesn't exist."
            (Path.Build.to_string_maybe_quoted fn)
            (Context_name.to_string ctx)
        ]
        ~hints:(User_message.did_you_mean (Context_name.to_string ctx) ~candidates))
  | Alias _ | Anonymous_action _ ->
    (* We never lookup such actions by target name, and their parent is under
       _build/.actions which load_dir rejects before no_rule_found is reached. *)
    Code_error.raise
      ?loc
      "Build_system.no_rule_found got anonymous action path"
      [ "fn", Path.Build.to_dyn fn ]
;;

let create_source_file_copies ~dir ~ctx_dir ~non_target_source_filenames =
  Filename.Array.Set.to_list_map non_target_source_filenames ~f:(fun filename ->
    let src_path = Path.Source.relative_fname dir filename in
    let build_path = Path.Build.append_source ctx_dir src_path in
    build_path, src_path)
;;

let compile_rules ~dir ~source_dirs ~source_file_copies rules =
  let check_for_source_dir_conflict rule target =
    if Filename.Array.Set.mem source_dirs target
    then report_rule_src_dir_conflict dir (Filename.to_string target) rule
  in
  let add_targets rules ~targets rule =
    Filename.Set.fold targets ~init:rules ~f:(fun target rules ->
      check_for_source_dir_conflict rule target;
      let target = Path.Build.relative_fname rule.targets.root target in
      Path.Build.Map.update rules target ~f:(function
        | None -> Some rule
        | Some other ->
          Some
            (report_rule_conflict
               target
               (Target_producer.Rule other)
               (Target_producer.Rule rule))))
  in
  let by_file_targets, by_directory_targets =
    List.fold_left
      rules
      ~init:(Path.Build.Map.empty, Path.Build.Map.empty)
      ~f:(fun (by_file_targets, by_directory_targets) rule ->
        assert (Path.Build.( = ) dir rule.Rule.targets.root);
        ( add_targets by_file_targets ~targets:rule.targets.files rule
        , add_targets by_directory_targets ~targets:rule.targets.dirs rule ))
  in
  let source_file_copies =
    source_file_copies
    |> Path.Build.Map.of_list_reducei ~f:(fun path a b ->
      report_rule_conflict
        path
        (Target_producer.Source_file_copy a)
        (Target_producer.Source_file_copy b))
  in
  (match
     Path.Build.Map.is_empty by_file_targets, Path.Build.Map.is_empty by_directory_targets
   with
   | true, _ | _, true -> ()
   | false, false ->
     Path.Build.Map.iter2
       by_file_targets
       by_directory_targets
       ~f:(fun target rule1 rule2 ->
         match rule1, rule2 with
         | None, _ | _, None -> ()
         | Some rule1, Some rule2 ->
           report_rule_conflict
             target
             (Target_producer.Rule rule1)
             (Target_producer.Rule rule2)));
  Path.Build.Map.iter2
    by_file_targets
    source_file_copies
    ~f:(fun target rule source_file_copy ->
      match rule, source_file_copy with
      | None, _ | _, None -> ()
      | Some rule, Some source_file_copy ->
        report_rule_conflict
          target
          (Target_producer.Rule rule)
          (Target_producer.Source_file_copy source_file_copy));
  Path.Build.Map.iter2
    by_directory_targets
    source_file_copies
    ~f:(fun target rule source_file_copy ->
      match rule, source_file_copy with
      | None, _ | _, None -> ()
      | Some rule, Some source_file_copy ->
        report_rule_conflict
          target
          (Target_producer.Source_file_copy source_file_copy)
          (Target_producer.Rule rule));
  { Loaded.by_file_targets; by_directory_targets; source_file_copies }
;;

let compute_alias_expansions ~(collected : Rules.Dir_rules.ready) ~dir =
  let+ aliases =
    let aliases = collected.aliases in
    if Alias.Name.Map.mem aliases Alias.Name.default
    then Memo.return aliases
    else
      (Build_config.get ()).implicit_default_alias dir
      >>| function
      | None -> aliases
      | Some expansion ->
        Alias.Name.Map.set
          aliases
          Alias.Name.default
          (Rules.Dir_rules.Alias_spec.singleton
             Loc.none
             (Rules.Dir_rules.Alias_spec.Deps expansion))
  in
  Alias.Name.Map.map aliases ~f:Rules.Dir_rules.Alias_spec.to_list
;;

let add_non_fallback_rules ~init ~dir ~source_filenames rules =
  List.fold_left rules ~init ~f:(fun acc (rule : Rule.t) ->
    match rule.mode with
    | Standard | Promote _ | Ignore_source_files -> rule :: acc
    | Fallback ->
      let source_filenames_for_targets =
        if not (Filename.Set.is_empty rule.targets.dirs)
        then
          Code_error.raise
            "Unexpected directory target in a Fallback rule"
            [ "targets", Targets.Validated.to_dyn rule.targets ];
        if Path.Build.equal dir rule.targets.root
        then
          rule.targets.files |> Filename.Set.to_list |> Filename.Array.Set.of_sorted_list
        else Filename.Array.Set.empty
      in
      if Filename.Array.Set.is_subset source_filenames_for_targets ~of_:source_filenames
      then (* All targets are present *)
        acc
      else if
        Filename.Array.Set.are_disjoint source_filenames_for_targets source_filenames
      then (* No target is present *)
        rule :: acc
      else (
        let absent_targets =
          Filename.Array.Set.diff source_filenames_for_targets source_filenames
        in
        let present_targets =
          Filename.Array.Set.diff source_filenames_for_targets absent_targets
        in
        let dir = Path.source (Path.Build.drop_build_context_exn rule.targets.root) in
        User_error.raise
          ~loc:(Rule.loc rule)
          [ Pp.text
              "Some of the targets of this fallback rule are present in the source tree, \
               and some are not. This is not allowed. Either none of the targets must be \
               present in the source tree, either they must all be."
          ; Pp.nop
          ; Pp.text "The following targets are present:"
          ; Pp.enumerate
              ~f:Path.pp
              (Filename.Array.Set.to_list_map
                 present_targets
                 ~f:(Path.relative_fname dir))
          ; Pp.nop
          ; Pp.text "The following targets are not:"
          ; Pp.enumerate
              ~f:Path.pp
              (Filename.Array.Set.to_list_map absent_targets ~f:(Path.relative_fname dir))
          ]))
;;

module Normal = struct
  type t =
    { build_dir_only_sub_dirs : Build_only_sub_dirs.t
    ; sources : (Rule.t Filename.Map.t * Filename.Array.Set.t) option
    ; directory_targets : Loc.t Path.Build.Map.t
    ; rules : Rules.t Memo.Lazy.t
    }

  (* [r] is the parent of the directory that redirects to it. The directory
       inherits its rules, not its sources. *)
  let combine_exn r { build_dir_only_sub_dirs; sources; directory_targets; rules } =
    { build_dir_only_sub_dirs =
        Build_only_sub_dirs.union r.build_dir_only_sub_dirs build_dir_only_sub_dirs
    ; sources
    ; directory_targets = Path.Build.Map.union_exn r.directory_targets directory_targets
    ; rules =
        Memo.lazy_ ~name:"union-rules" (fun () ->
          let+ r = Memo.Lazy.force r.rules
          and+ r' = Memo.Lazy.force rules in
          Rules.union r r')
    }
  ;;

  let check_keys_are_descendant ~of_:dir ~what map =
    Path.Build.Map.iteri map ~f:(fun p _ ->
      if not (Path.Build.is_descendant p ~of_:dir)
      then
        Code_error.raise
          (sprintf
             "[gen_rules] returned %s in a directory that is not a descendant of the \
              directory it was called for"
             what)
          [ "dir", Path.Build.to_dyn dir; "example", Path.Build.to_dyn p ])
  ;;

  let check_all_rules_are_descendant ~of_:dir rules =
    match
      Path.Build.Map.find_key (Rules.to_map rules) ~f:(fun p ->
        not (Path.Build.is_descendant p ~of_:dir))
    with
    | None -> ()
    | Some p ->
      let dir_rules = Rules.find rules (Path.build p) |> Rules.Dir_rules.consume in
      Code_error.raise
        "[gen_rules] returned rules in a directory that is not a descendant of the \
         directory it was called for"
        [ "dir", Path.Build.to_dyn dir
        ; ( "example"
          , match dir_rules with
            | { rules = r :: _; _ } ->
              Dyn.Variant
                ("Rule", [ Dyn.Record [ "targets", Targets.Validated.to_dyn r.targets ] ])
            | { rules = []; aliases } ->
              (match Alias.Name.Map.choose aliases with
               | None ->
                 Code_error.raise
                   "Rules.to_map returned an empty Dir_rules"
                   [ "dir", Path.Build.to_dyn p ]
               | Some (name, _) ->
                 Dyn.Variant
                   ( "Alias"
                   , [ Dyn.Record
                         [ "dir", Path.Build.to_dyn p; "name", Alias.Name.to_dyn name ]
                     ] )) )
        ]
  ;;

  let make_rules_gen_result
        ~of_
        { Gen_rules.Rules.build_dir_only_sub_dirs; sources; directory_targets; rules }
    =
    check_keys_are_descendant ~of_ ~what:"directory target" directory_targets;
    check_keys_are_descendant ~of_ ~what:"sub-directories" build_dir_only_sub_dirs;
    let rules =
      Memo.lazy_ ~name:"check-rules-are-descendant" (fun () ->
        let+ rules = rules in
        check_all_rules_are_descendant ~of_ rules;
        rules)
    in
    { build_dir_only_sub_dirs; sources; directory_targets; rules }
  ;;
end

type gen_rules_result =
  | Under_directory_target of { directory_target_ancestor : Path.Build.t }
  | Normal of Normal.t

let call_rules_generator
      ~parent_rules
      { Build_directory.dir; context_name; context_type = _; sub_dir }
  =
  let sub_dir_components = Path.Source.explode sub_dir |> Filename.L.to_string in
  (Build_config.get ()).rule_generator context_name ~dir sub_dir_components
  >>| function
  | Rules rules -> Normal (Normal.make_rules_gen_result ~of_:dir rules)
  | Unknown_context ->
    Code_error.raise
      "[gen_rules] did not specify rules for the context"
      [ "context_name", Context_name.to_dyn context_name ]
  | Redirect_to_parent child ->
    (match parent_rules with
     | None ->
       Code_error.raise
         "[gen_rules] returned Redirect_to_parent on a root directory"
         [ "context_name", Context_name.to_dyn context_name ]
     | Some parent ->
       let child = Normal.make_rules_gen_result ~of_:dir child in
       Normal (Normal.combine_exn parent child))
;;

let rec gen_rules_impl d =
  match Build_directory.parent d with
  | None -> call_rules_generator ~parent_rules:None d
  | Some _ when Build_directory.is_build_only_root d ->
    call_rules_generator ~parent_rules:None d
  | Some d' ->
    gen_rules d'
    >>= (function
     | Under_directory_target _ as res -> Memo.return res
     | Normal rules ->
       if Path.Build.Map.mem rules.directory_targets d.dir
       then Memo.return (Under_directory_target { directory_target_ancestor = d.dir })
       else call_rules_generator ~parent_rules:(Some rules) d)

and gen_rules x = Memo.exec (Lazy.force gen_rules_memo) x

and gen_rules_memo =
  lazy (Memo.create ~input:(module Build_directory) "gen-rules" gen_rules_impl)
;;

(* The source sub-directories the rules of [dir] declare. *)
let declared_source_subdirs ~dir =
  Build_directory.find dir
  >>= function
  | None -> Memo.return Filename.Array.Set.empty
  | Some parent ->
    let+ parent_rules = gen_rules parent in
    (match parent_rules with
     | Under_directory_target _ -> Filename.Array.Set.empty
     | Normal { sources = None; _ } -> Filename.Array.Set.empty
     | Normal { sources = Some (_, dirs); _ } -> dirs)
;;

let report_rule_internal_dir_conflict target_name loc =
  User_error.raise
    ~loc
    [ Pp.textf
        "This rule defines a target %S whose name conflicts with an internal directory \
         used by Dune. Please use a different name."
        (Filename.to_string target_name)
    ]
;;

type source_paths_to_ignore =
  { filenames : Filename.Array.Set.t
  ; dirnames : Filename.Array.Set.t
  }

(* Compute source paths ignored by specific rules *)
let source_paths_to_ignore ~dir rules : source_paths_to_ignore =
  let of_filename_set set =
    Filename.Set.to_list set |> Filename.Array.Set.of_sorted_list
  in
  let rec iter ~filenames ~dirnames rules =
    match rules with
    | [] -> { filenames = of_filename_set filenames; dirnames = of_filename_set dirnames }
    | { Rule.targets; mode; _ } :: rules when Path.Build.equal dir targets.root ->
      let target_filenames = targets.files in
      let target_dirnames = targets.dirs in
      (match mode with
       | Standard | Fallback -> iter ~filenames ~dirnames rules
       | Ignore_source_files ->
         iter
           ~filenames:(Filename.Set.union filenames target_filenames)
           ~dirnames:(Filename.Set.union dirnames target_dirnames)
           rules
       | Promote { only; _ } ->
         (* Note that the [only] predicate applies to the files inside the
              directory targets rather than to directory names themselves. *)
         let target_filenames =
           match only with
           | None -> target_filenames
           | Some pred ->
             let is_promoted filename = Predicate.test pred filename in
             Filename.Set.filter target_filenames ~f:is_promoted
         in
         iter
           ~filenames:(Filename.Set.union filenames target_filenames)
           ~dirnames:(Filename.Set.union dirnames target_dirnames)
           rules)
    | _ :: rules -> iter ~filenames ~dirnames rules
  in
  iter ~filenames:Filename.Set.empty ~dirnames:Filename.Set.empty rules
;;

module Source_files_and_dirs = struct
  type t =
    { source_filenames : Filename.Array.Set.t
    ; source_dirs : Filename.Array.Set.t
    }

  let empty =
    { source_filenames = Filename.Array.Set.empty
    ; source_dirs = Filename.Array.Set.empty
    }
  ;;
end

let source_files_and_dirs source_paths_to_ignore dir =
  (* Take into account the source files *)
  let+ source_filenames, source_dirs =
    let+ filenames, dirnames =
      let module Source_tree = (val (Build_config.get ()).source_tree) in
      Source_tree.find_dir dir
      >>| function
      | None -> Filename.Array.Set.empty, Filename.Array.Set.empty
      | Some dir -> Source_tree.Dir.filenames dir, Source_tree.Dir.sub_dir_names dir
    in
    ( Filename.Array.Set.diff filenames source_paths_to_ignore.filenames
    , Filename.Array.Set.diff dirnames source_paths_to_ignore.dirnames )
  in
  (* Compile the rules and cleanup stale artifacts *)
  { Source_files_and_dirs.source_filenames; source_dirs }
;;

let validate_directory_targets ~dir ~real_directory_targets ~directory_targets =
  if
    not
      (Path.Build.Map.equal real_directory_targets directory_targets ~equal:(fun _ _ ->
         (* The locations should match if the declaration knows which
               rule will generate the directory, but it's not necessary
               as the rule's actual location has higher priority. *)
         true))
  then (
    let mismatched_directories =
      let error message loc =
        Dyn.record [ "message", Dyn.string message; "loc", Loc.to_dyn_hum loc ]
      in
      Path.Build.Map.merge
        real_directory_targets
        directory_targets
        ~f:(fun _ generated declared ->
          match generated, declared with
          | None, None | Some _, Some _ -> None
          | Some loc, None -> Some (error "not declared" loc)
          | None, Some loc -> Some (error "not generated" loc))
    in
    Code_error.raise
      "gen_rules returned a set of directory targets that doesn't match the set of \
       directory targets from returned rules"
      [ "dir", Path.Build.to_dyn dir
      ; "mismatched_directories", Path.Build.Map.to_dyn Fun.id mismatched_directories
      ])
;;

(** A directory is only allowed to be generated if its parent knows about it.
      This restriction is necessary to prevent stale artifact deletion from
      removing that directory. *)
type restriction =
  | Unrestricted
  | Restricted of Path.Unspecified.w Dir_set.t

let source_subdirs_of_build_dir ~dir =
  let module Source_tree = (val (Build_config.get ()).source_tree) in
  let corresponding_source_dir =
    match Dpath.analyse_target dir with
    | Alias _ | Anonymous_action _ | Other _ -> Memo.return None
    | Regular (_ctx, sub_dir) -> Source_tree.find_dir sub_dir
  in
  corresponding_source_dir
  >>| function
  | None -> Filename.Array.Set.empty
  | Some dir -> Source_tree.Dir.sub_dir_names dir
;;

let rec load_build_dir ~dir : Loaded.t Memo.t =
  Memo.exec (Lazy.force load_build_dir_memo) dir

and allowed_dirs ~dir ~subdir : restriction Memo.t =
  let* subdirs = source_subdirs_of_build_dir ~dir
  and* declared = declared_source_subdirs ~dir in
  if Filename.Array.Set.mem subdirs subdir || Filename.Array.Set.mem declared subdir
  then Memo.return Unrestricted
  else
    let+ loaded = load_build_dir ~dir in
    Restricted
      (match loaded with
       | Build { allowed_subdirs; _ } -> Dir_set.descend allowed_subdirs subdir
       | Under_directory_target { directory_target_ancestor } ->
         Code_error.raise
           "Load_rules.allowed_dirs: parent is under a directory target"
           [ "dir", Path.Build.to_dyn dir
           ; "subdir", Filename.to_dyn subdir
           ; "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor
           ])

and allowed_by_parent ~dir =
  allowed_dirs ~dir:(Path.Build.parent_exn dir) ~subdir:(Path.Build.basename dir)

and descendants_to_keep
      ({ Build_directory.dir; context_name = _; context_type; sub_dir } as build_dir)
      (build_dir_only_sub_dirs : Subdir_set.t)
      ~source_dirs
      rules_produced
  =
  let+ allowed_by_parent =
    match context_type, Path.Source.to_string sub_dir with
    | With_sources _, ".dune" ->
      (* GROSS HACK: this is to avoid a cycle as the rules for all
           directories force the generation of ".dune/configurator". We need a
           better way to deal with such cases. *)
      Memo.return Unrestricted
    | _ ->
      if Build_directory.is_build_only_root build_dir
      then Memo.return Unrestricted
      else allowed_by_parent ~dir
  in
  let allowed_grand_descendants_of_parent =
    match allowed_by_parent with
    | Unrestricted ->
      (* In this case the parent isn't going to be able to create any
           generated grand descendant directories. Rules that attempt to do
           so may run into the [allowed_by_parent] check or will be simply
           ignored. *)
      Dir_set.empty
    | Restricted restriction ->
      (match Path.Build.Map.find (Rules.to_map rules_produced) dir with
       | Some rules when not (Dir_set.here restriction) ->
         Code_error.raise
           "Generated rules in a directory not allowed by the parent"
           [ "dir", Path.Build.to_dyn dir
           ; "rules", Rules.Dir_rules.to_dyn rules
           ; "restriction", Dir_set.to_dyn restriction
           ]
       | _ -> restriction)
  in
  let rules_generated_in =
    Rules.to_map rules_produced
    |> Path.Build.Map.foldi ~init:Dir_set.empty ~f:(fun p _ acc ->
      match Path.Local_gen.descendant ~of_:dir p with
      | None -> acc
      | Some p -> Dir_set.union acc (Dir_set.singleton p))
  in
  let subdirs_to_keep =
    if Filename.Array.Set.is_empty source_dirs
    then Subdir_set.to_dir_set build_dir_only_sub_dirs
    else (
      let source_dirs =
        Filename.Array.Set.fold source_dirs ~init:Filename.Set.empty ~f:(fun fn acc ->
          Filename.Set.add acc fn)
        |> Subdir_set.of_set
      in
      Subdir_set.union build_dir_only_sub_dirs source_dirs |> Subdir_set.to_dir_set)
  in
  Dir_set.union_all
    [ rules_generated_in; subdirs_to_keep; allowed_grand_descendants_of_parent ]

and load_build_directory_exn
      ({ Build_directory.dir; context_name; context_type; sub_dir } as build_dir)
  : Loaded.t Memo.t
  =
  (* Load all the rules *)
  gen_rules build_dir
  >>= function
  | Under_directory_target { directory_target_ancestor } ->
    Memo.return (Loaded.Under_directory_target { directory_target_ancestor })
  | Normal { rules; build_dir_only_sub_dirs; directory_targets; sources } ->
    let build_dir_only_sub_dirs =
      Path.Build.Map.find build_dir_only_sub_dirs dir
      |> Option.value ~default:Subdir_set.empty
    in
    if
      not
        (Subdir_set.is_empty build_dir_only_sub_dirs
         || Path.Build.Map.is_empty directory_targets)
    then
      Path.Build.Map.iteri directory_targets ~f:(fun dir_target loc ->
        let name = Path.Build.basename dir_target in
        if
          Path.Build.equal (Path.Build.parent_exn dir_target) dir
          && Subdir_set.mem build_dir_only_sub_dirs name
        then report_rule_internal_dir_conflict name loc);
    let* rules_produced = Memo.Lazy.force rules in
    let rules =
      let dir = Path.build dir in
      Rules.find rules_produced dir
    in
    let collected = Rules.Dir_rules.consume rules in
    let rules = collected.rules in
    (* Compute the set of sources and targets promoted to the source tree that
         must not be copied to the build directory. *)
    (* Take into account the source files *)
    let* { source_filenames; source_dirs } =
      match context_type, sources with
      | Empty, None -> Memo.return Source_files_and_dirs.empty
      | (Empty | With_sources _), _ ->
        (* Directory targets are already checked above. *)
        if not (Subdir_set.is_empty build_dir_only_sub_dirs)
        then
          List.iter rules ~f:(fun ({ Rule.targets; _ } as rule) ->
            if Path.Build.equal dir targets.root
            then (
              match
                Filename.Set.find
                  targets.files
                  ~f:(Subdir_set.mem build_dir_only_sub_dirs)
              with
              | None -> ()
              | Some target_name ->
                report_rule_internal_dir_conflict target_name (Rule.loc rule)));
        let source_paths_to_ignore = source_paths_to_ignore ~dir rules in
        (match sources with
         | Some (files, dirs) ->
           Memo.return
             { Source_files_and_dirs.source_filenames =
                 Filename.Array.Set.diff
                   (Filename.Map.keys files |> Filename.Array.Set.of_sorted_list)
                   source_paths_to_ignore.filenames
             ; source_dirs = Filename.Array.Set.diff dirs source_paths_to_ignore.dirnames
             }
         | None -> source_files_and_dirs source_paths_to_ignore sub_dir)
    in
    let source_file_copies, copy_rules =
      match sources with
      | Some (files, _) ->
        ( []
        , Filename.Array.Set.to_list_map source_filenames ~f:(Filename.Map.find_exn files)
        )
      | None ->
        let ctx_dir = Context_name.build_dir context_name in
        ( create_source_file_copies
            ~dir:sub_dir
            ~ctx_dir
            ~non_target_source_filenames:source_filenames
        , [] )
    in
    (* Compile the rules and cleanup stale artifacts *)
    let rules =
      (* Filter out fallback rules *)
      if Filename.Array.Set.is_empty source_filenames
      then
        (* If there are no source files to copy, fallback rules are
             automatically kept *)
        rules
      else add_non_fallback_rules ~init:copy_rules ~dir ~source_filenames rules
    in
    let* descendants_to_keep =
      descendants_to_keep build_dir build_dir_only_sub_dirs ~source_dirs rules_produced
    in
    let rules_here = compile_rules ~dir ~source_dirs ~source_file_copies rules in
    validate_directory_targets
      ~dir
      ~real_directory_targets:(Rules.directory_targets rules_produced)
      ~directory_targets;
    (let subdirs_to_keep = Subdir_set.of_dir_set descendants_to_keep in
     remove_old_artifacts ~dir ~rules_here ~subdirs_to_keep;
     remove_old_sub_dirs_in_anonymous_actions_dir
       ~dir:
         (Path.Build.append_local
            Dpath.Build.anonymous_actions_dir
            (Path.Build.local dir))
       ~subdirs_to_keep);
    let+ aliases =
      match context_type with
      | With_sources _ -> compute_alias_expansions ~collected ~dir
      | Empty ->
        if not (Alias.Name.Map.is_empty collected.aliases)
        then
          Code_error.raise
            "Unexpected aliases in context without sources"
            [ "dir", Path.Build.to_dyn dir
            ; ( "aliases"
              , Dyn.list Alias.Name.to_dyn (Alias.Name.Map.keys collected.aliases) )
            ];
        Memo.return Alias.Name.Map.empty
    in
    Loaded.Build { Loaded.allowed_subdirs = descendants_to_keep; rules_here; aliases }

and load_build_dir_impl dir : Loaded.t Memo.t =
  Dune_trace.emit Debug (fun () -> Dune_trace.Event.load_dir (Path.build dir));
  if Path.Build.is_root dir
  then
    let+ contexts = Memo.Lazy.force (Build_config.get ()).contexts in
    let allowed_subdirs =
      Dpath.Build.anonymous_actions_dir_basename
      :: Context_name.Map.to_list_map contexts ~f:(fun name _ ->
        Context_name.to_filename name)
      |> Subdir_set.of_list
      |> Subdir_set.to_dir_set
    in
    Loaded.no_rules ~allowed_subdirs
  else
    Build_directory.find dir
    >>= function
    | None -> Memo.return Loaded.empty
    | Some build_dir -> load_build_directory_exn build_dir

and load_build_dir_memo =
  lazy (Memo.create "load-dir" ~input:(module Path.Build) load_build_dir_impl)
;;

let lookup_alias alias =
  load_build_dir ~dir:(Alias.dir alias)
  >>| function
  | Build { aliases; _ } -> Alias.Name.Map.find aliases (Alias.name alias)
  | Under_directory_target _ -> None
;;

let is_under_directory_target p =
  match Path.Build.parent p with
  | None -> Memo.return false
  | Some dir ->
    Build_directory.find dir
    >>= (function
     | None -> Memo.return false
     | Some d ->
       gen_rules d
       >>| (function
        | Under_directory_target _ -> true
        | Normal { directory_targets; _ } -> Path.Build.Map.mem directory_targets p))
;;

let get_target path =
  match Path.Build.parent path with
  | None -> Memo.return None
  | Some dir ->
    load_build_dir ~dir
    >>= (function
     | Build { rules_here; _ } ->
       Memo.return
         (match Path.Build.Map.find rules_here.by_file_targets path with
          | Some rule -> Some (Target_producer.Rule rule)
          | None ->
            (match Path.Build.Map.find rules_here.source_file_copies path with
             | Some src -> Some (Target_producer.Source_file_copy src)
             | None ->
               Path.Build.Map.find rules_here.by_directory_targets path
               |> Option.map ~f:(fun rule -> Target_producer.Rule rule)))
     | Under_directory_target { directory_target_ancestor } ->
       load_build_dir ~dir:(Path.Build.parent_exn directory_target_ancestor)
       >>| (function
        | Under_directory_target _ ->
          Code_error.raise
            "Load_rules.get_target: unexpected loaded dir for directory target ancestor"
            [ "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor ]
        | Build { rules_here; _ } ->
          (match
             Path.Build.Map.find rules_here.by_directory_targets directory_target_ancestor
           with
           | Some rule -> Some (Target_producer.Rule rule)
           | None ->
             Code_error.raise
               "Load_rules.get_target: missing rule for directory target ancestor"
               [ "path", Path.Build.to_dyn path
               ; "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor
               ])))
;;

let get_rule path =
  match Path.as_in_build_dir path with
  | None -> Memo.return None
  | Some path ->
    get_target path
    >>| (function
     | Some (Rule rule) -> Some rule
     | None | Some (Source_file_copy _) -> None)
;;

type rule_or_source =
  | Source of Digest.t
  | Rule of Path.Build.t * Rule.t
  | Source_file_copy of
      { src : Path.Source.t
      ; dst : Path.Build.t
      }

let get_rule_or_source path =
  match Path.destruct_build_dir path with
  | `Outside (In_source_dir source) ->
    Code_error.raise
      "Rule dependencies must be build or external paths"
      [ "path", Path.Source.to_dyn source ]
  | `Outside (External path) ->
    let+ digest = Fs_memo.file_digest_exn ~loc:Current_rule_loc.get path in
    Source digest
  | `Inside path ->
    get_target path
    >>= (function
     | Some (Source_file_copy src) -> Memo.return (Source_file_copy { src; dst = path })
     | Some (Rule rule) -> Memo.return (Rule (path, rule))
     | None ->
       let* loc = Current_rule_loc.get () in
       no_rule_found ~loc path)
;;

let get_alias_definition alias =
  lookup_alias alias
  >>= function
  | None ->
    let open Pp.O in
    let+ loc = Current_rule_loc.get () in
    User_error.raise ?loc [ Pp.text "No rule found for " ++ Alias.describe alias ]
  | Some x -> Memo.return x
;;

type target_type =
  | File
  | Directory

type is_target =
  | No
  | Yes of target_type
  | Under_directory_target_so_cannot_say

let is_target file =
  match Path.Build.parent file with
  | None -> Memo.return No
  | Some dir ->
    load_build_dir ~dir
    >>| (function
     | Build { rules_here; _ } ->
       if
         Path.Build.Map.mem rules_here.by_file_targets file
         || Path.Build.Map.mem rules_here.source_file_copies file
       then Yes File
       else if Path.Build.Map.mem rules_here.by_directory_targets file
       then Yes Directory
       else No
     | Under_directory_target _ -> Under_directory_target_so_cannot_say)
;;
