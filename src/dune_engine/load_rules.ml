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
  module File_target = struct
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
  end

  type rules_here =
    { by_file_targets : File_target.t Filename.Map.t
    ; by_directory_targets : Rule.t Filename.Map.t
    }

  type build =
    { allowed_subdirs : Path.Unspecified.w Dir_set.t
    ; rules_here : rules_here
    ; aliases : (Loc.t * Rules.Dir_rules.Alias_spec.item) list Alias.Name.Map.t
    }

  type t =
    | Build of build
    | Under_directory_target of { directory_target_ancestor : Path.Build.t }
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

  let find dir : t Memo.t =
    match Dpath.Target_dir.of_target dir with
    | Regular Root | Anonymous_action _ | Invalid _ ->
      let+ loc = Current_rule_loc.get () in
      User_error.raise
        ?loc
        [ Pp.textf
            "%s is an internal directory reserved by Dune."
            (Path.Build.to_string_maybe_quoted dir)
        ]
    | Regular (With_context (context_name, sub_dir)) ->
      let* contexts = Memo.Lazy.force (Build_config.get ()).contexts in
      (match Context_name.Map.find contexts context_name with
       | Some context_type -> Memo.return { dir; context_name; context_type; sub_dir }
       | None ->
         let+ loc = Current_rule_loc.get () in
         let candidates =
           Context_name.Map.to_list_map contexts ~f:(fun name _ ->
             Context_name.to_string name)
         in
         User_error.raise
           ?loc
           [ Pp.textf
               "Trying to load %s but build context %s doesn't exist."
               (Path.Build.to_string_maybe_quoted dir)
               (Context_name.to_string context_name)
           ]
           ~hints:
             (User_message.did_you_mean (Context_name.to_string context_name) ~candidates))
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

let report_rule_conflict fn (rule' : Loaded.File_target.t) (rule : Loaded.File_target.t) =
  let fn = Path.build fn in
  let hints =
    match rule, rule' with
    | Source_file_copy _, _ | _, Source_file_copy _ ->
      [ Pp.textf
          "rm -f %s"
          (Path.to_string_maybe_quoted (Path.drop_optional_build_context fn))
      ]
    | Rule _, Rule _ -> []
  in
  let compound =
    let loc_of_rule = function
      | Loaded.File_target.Rule { info = From_dune_file loc; _ }
        when not (Loc.is_none loc) -> Some loc
      | Rule _ | Source_file_copy _ -> None
    in
    match loc_of_rule rule', loc_of_rule rule with
    | Some loc1, Some loc2 ->
      let main =
        User_message.make
          ~loc:loc1
          ~hints
          [ Pp.textf "Multiple rules generated for %s." (Path.to_string_maybe_quoted fn) ]
      in
      let related =
        [ User_message.make ~loc:loc2 [ Pp.text "Conflicting rule defined here" ] ]
      in
      [ Compound_user_error.make ~main ~related ]
    | Some loc, None | None, Some loc ->
      let other =
        match rule', rule with
        | Source_file_copy _, _ | _, Source_file_copy _ ->
          " (conflicts with file present in source tree)"
        | Rule _, Rule _ -> " (conflicts with an internal rule)"
      in
      let main =
        User_message.make
          ~loc
          ~hints
          [ Pp.textf
              "Multiple rules generated for %s%s."
              (Path.to_string_maybe_quoted fn)
              other
          ]
      in
      [ Compound_user_error.make ~main ~related:[] ]
    | None, None -> []
  in
  User_error.raise
    ~compound
    [ Pp.textf "Multiple rules generated for %s:" (Path.to_string_maybe_quoted fn)
    ; Pp.enumerate ~f:Loaded.File_target.describe [ rule'; rule ]
    ]
    ~hints
;;

let remove_subdir_if_stale ~dir ~subdirs_to_keep fn =
  if not (Subdir_set.mem subdirs_to_keep fn)
  then Rule_cache.delete_subtree (Path.Build.relative_fname dir fn)
;;

let rec remove_non_dir_ancestor path =
  if not (Path.Build.is_root path)
  then (
    match Path.Untracked.lstat (Path.build path) with
    | Ok { st_kind = S_DIR; _ } -> ()
    | Ok _ ->
      Rule_cache.remove_target path;
      (match Fpath.unlink (Path.Build.to_string path) with
       | Success | Does_not_exist | Is_a_directory -> ()
       | Error _ -> Fpath.unlink_exn ~chmod:true (Path.Build.to_string path))
    | Error (Unix.ENOTDIR, _, _) ->
      Option.iter (Path.Build.parent path) ~f:remove_non_dir_ancestor
    | Error (Unix.ENOENT, _, _) -> ()
    | Error unix_error ->
      User_error.raise
        [ Pp.textf "Unable to read directory %s" (Path.Build.to_string_maybe_quoted path)
        ; Unix_error.Detailed.pp_reason unix_error
        ])
;;

let readdir_build_dir_for_cleanup dir =
  match Path.Untracked.readdir_unsorted_with_kinds (Path.build dir) with
  | Ok files -> files
  | Error (Unix.ENOENT, _, _) -> []
  | Error (Unix.ENOTDIR, _, _) ->
    remove_non_dir_ancestor dir;
    []
  | Error unix_error ->
    User_error.raise
      [ Pp.textf "Unable to read directory %s" (Path.Build.to_string_maybe_quoted dir)
      ; Unix_error.Detailed.pp_reason unix_error
      ]
;;

let remove_old_artifacts
      ~dir
      ~(rules_here : Loaded.rules_here)
      ~(subdirs_to_keep : Subdir_set.t)
  =
  readdir_build_dir_for_cleanup dir
  |> List.iter ~f:(fun (fn, kind) ->
    let path_is_a_target =
      Filename.Map.mem rules_here.by_file_targets fn
      || Filename.Map.mem rules_here.by_directory_targets fn
    in
    if not path_is_a_target
    then (
      match kind with
      | Unix.S_DIR -> remove_subdir_if_stale ~dir ~subdirs_to_keep fn
      | _ ->
        let path = Path.Build.relative_fname dir fn in
        let () = Rule_cache.remove_target path in
        Fpath.unlink_exn ~chmod:true (Path.Build.to_string path)))
;;

(* We don't remove files in there as we don't know upfront if they are stale or
   not. *)
let remove_old_sub_dirs_in_anonymous_actions_dir ~dir ~(subdirs_to_keep : Subdir_set.t) =
  readdir_build_dir_for_cleanup dir
  |> List.iter ~f:(fun (fn, kind) ->
    match kind with
    | Unix.S_DIR -> remove_subdir_if_stale ~dir ~subdirs_to_keep fn
    | _ -> ())
;;

let no_rule_found fn =
  let+ loc = Current_rule_loc.get () in
  User_error.raise ?loc [ Pp.textf "No rule found for %s" (Dpath.describe_target fn) ]
;;

let compile_rules ~dir ~sub_dir ~source_dirs ~source_filenames rules =
  let check_for_source_dir_conflict rule target =
    if Filename.Array.Set.mem source_dirs target
    then report_rule_src_dir_conflict dir (Filename.to_string target) rule
  in
  let report_conflict target rule1 rule2 =
    report_rule_conflict (Path.Build.relative_fname dir target) rule1 rule2
  in
  let by_file_targets, by_directory_targets =
    List.fold_left
      rules
      ~init:(Filename.Map.empty, Filename.Map.empty)
      ~f:(fun (by_file_targets, by_directory_targets) rule ->
        if not (Path.Build.equal dir rule.Rule.targets.root)
        then
          Code_error.raise
            "Load_rules.compile_rules: rule targets root does not match dir"
            [ "dir", Path.Build.to_dyn dir
            ; "targets_root", Path.Build.to_dyn rule.Rule.targets.root
            ];
        ( Filename.Set.fold rule.targets.files ~init:by_file_targets ~f:(fun target acc ->
            check_for_source_dir_conflict rule target;
            Filename.Map.update acc target ~f:(function
              | None -> Some (Loaded.File_target.Rule rule)
              | Some other -> report_conflict target other (Rule rule)))
        , Filename.Set.fold
            rule.targets.dirs
            ~init:by_directory_targets
            ~f:(fun target acc ->
              check_for_source_dir_conflict rule target;
              Filename.Map.update acc target ~f:(function
                | None -> Some rule
                | Some other -> report_conflict target (Rule other) (Rule rule))) ))
  in
  let by_file_targets =
    Filename.Array.Set.fold source_filenames ~init:by_file_targets ~f:(fun target acc ->
      let src = Path.Source.relative_fname sub_dir target in
      Filename.Map.update acc target ~f:(function
        | None -> Some (Loaded.File_target.Source_file_copy src)
        | Some other -> report_conflict target other (Source_file_copy src)))
  in
  if not (Filename.Map.is_empty by_file_targets)
  then
    Filename.Map.iteri by_directory_targets ~f:(fun target dir_rule ->
      Filename.Map.find by_file_targets target
      |> Option.iter ~f:(fun file_target ->
        report_conflict target file_target (Rule dir_rule)));
  { Loaded.by_file_targets; by_directory_targets }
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

let add_non_fallback_rules ~init ~source_filenames rules =
  let is_source_file = Filename.Array.Set.mem source_filenames in
  List.fold_left rules ~init ~f:(fun acc (rule : Rule.t) ->
    match rule.mode with
    | Standard | Promote _ | Ignore_source_files -> rule :: acc
    | Fallback ->
      if not (Filename.Set.is_empty rule.targets.dirs)
      then
        Code_error.raise
          "Unexpected directory target in a Fallback rule"
          [ "targets", Targets.Validated.to_dyn rule.targets ];
      if Filename.Set.for_all rule.targets.files ~f:is_source_file
      then (* All targets are present *)
        acc
      else if not (Filename.Set.exists rule.targets.files ~f:is_source_file)
      then (* No target is present *)
        rule :: acc
      else (
        let present_targets, absent_targets =
          Filename.Set.partition rule.targets.files ~f:is_source_file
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
              (Filename.Set.to_list_map present_targets ~f:(Path.relative_fname dir))
          ; Pp.nop
          ; Pp.text "The following targets are not:"
          ; Pp.enumerate
              ~f:Path.pp
              (Filename.Set.to_list_map absent_targets ~f:(Path.relative_fname dir))
          ]))
;;

module Normal = struct
  type t =
    { build_dir_only_sub_dirs : Build_only_sub_dirs.t
    ; directory_targets : Loc.t Path.Build.Map.t
    ; rules : Rules.t Memo.Lazy.t
    ; rules_generated_in : Path.Unspecified.w Dir_set.t Memo.Lazy.t
    }

  let combine_exn
        ~subdir
        r
        { build_dir_only_sub_dirs; directory_targets; rules; rules_generated_in }
    =
    { build_dir_only_sub_dirs =
        Build_only_sub_dirs.union r.build_dir_only_sub_dirs build_dir_only_sub_dirs
    ; directory_targets = Path.Build.Map.union_exn r.directory_targets directory_targets
    ; rules =
        Memo.lazy_ ~name:"union-rules" (fun () ->
          let+ r = Memo.Lazy.force r.rules
          and+ r' = Memo.Lazy.force rules in
          Rules.union r r')
    ; rules_generated_in =
        Memo.lazy_ ~name:"descend-rules-generated-in" (fun () ->
          let+ parent = Memo.Lazy.force r.rules_generated_in
          and+ child = Memo.Lazy.force rules_generated_in in
          Dir_set.union (Dir_set.descend parent subdir) child)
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
    Path.Build.Map.iteri (Rules.to_map rules) ~f:(fun p dir_rules ->
      if not (Path.Build.is_descendant p ~of_:dir)
      then (
        let dir_rules = Rules.Dir_rules.consume dir_rules in
        Code_error.raise
          "[gen_rules] returned rules in a directory that is not a descendant of the \
           directory it was called for"
          [ "dir", Path.Build.to_dyn dir
          ; ( "example"
            , match dir_rules with
              | { rules = r :: _; _ } ->
                Dyn.Variant
                  ( "Rule"
                  , [ Dyn.Record [ "targets", Targets.Validated.to_dyn r.targets ] ] )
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
          ]))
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

  let make_rules_gen_result
        ~of_
        { Gen_rules.Rules.build_dir_only_sub_dirs; directory_targets; rules }
    =
    check_keys_are_descendant ~of_ ~what:"directory target" directory_targets;
    check_keys_are_descendant ~of_ ~what:"sub-directories" build_dir_only_sub_dirs;
    let rules =
      Memo.lazy_ ~name:"check-rules-are-descendant" (fun () ->
        let+ rules = rules in
        check_all_rules_are_descendant ~of_ rules;
        validate_directory_targets
          ~dir:of_
          ~real_directory_targets:(Rules.directory_targets rules)
          ~directory_targets;
        rules)
    in
    let rules_generated_in =
      Memo.lazy_ ~name:"rules-generated-in" (fun () ->
        let+ rules = Memo.Lazy.force rules in
        Rules.to_map rules
        |> Path.Build.Map.foldi ~init:Dir_set.empty ~f:(fun p _ acc ->
          match Path.Local_gen.descendant ~of_ p with
          | None -> acc
          | Some p -> Dir_set.union acc (Dir_set.singleton p)))
    in
    { build_dir_only_sub_dirs; directory_targets; rules; rules_generated_in }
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
  | Redirect_to_parent child ->
    (match parent_rules with
     | None ->
       Code_error.raise
         "[gen_rules] returned Redirect_to_parent on a root directory"
         [ "context_name", Context_name.to_dyn context_name ]
     | Some parent ->
       let child = Normal.make_rules_gen_result ~of_:dir child in
       Normal (Normal.combine_exn ~subdir:(Path.Build.basename dir) parent child))
;;

let gen_rules =
  let memo =
    Memo.create_rec
      ~input:(module Build_directory)
      "gen-rules"
      (fun gen_rules d ->
         match Build_directory.parent d with
         | None -> call_rules_generator ~parent_rules:None d
         | Some d' ->
           gen_rules d'
           >>= (function
            | Under_directory_target _ as res -> Memo.return res
            | Normal rules ->
              if Path.Build.Map.mem rules.directory_targets d.dir
              then
                Memo.return (Under_directory_target { directory_target_ancestor = d.dir })
              else call_rules_generator ~parent_rules:(Some rules) d))
  in
  Memo.exec memo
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

(* Compute source paths ignored by specific rules *)
let source_paths_to_ignore rules =
  let filenames, dirnames =
    List.fold_left
      rules
      ~init:(Filename.Set.empty, Filename.Set.empty)
      ~f:(fun ((filenames, dirnames) as acc) { Rule.targets; mode; _ } ->
        match mode with
        | Standard | Fallback -> acc
        | Ignore_source_files | Promote { only = None; _ } ->
          ( Filename.Set.union filenames targets.files
          , Filename.Set.union dirnames targets.dirs )
        | Promote { only = Some pred; _ } ->
          (* Note that the [only] predicate applies to the files inside the
             directory targets rather than to directory names themselves. *)
          let target_filenames =
            Filename.Set.filter targets.files ~f:(Predicate.test pred)
          in
          ( Filename.Set.union filenames target_filenames
          , Filename.Set.union dirnames targets.dirs ))
  in
  let of_filename_set set =
    Filename.Set.to_list set |> Filename.Array.Set.of_sorted_list
  in
  of_filename_set filenames, of_filename_set dirnames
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

let source_files_and_dirs ~rules dir =
  let module Source_tree = (val (Build_config.get ()).source_tree) in
  Source_tree.find_dir dir
  >>| function
  | None -> Source_files_and_dirs.empty
  | Some dir ->
    let filenames = Source_tree.Dir.filenames dir in
    let dirnames = Source_tree.Dir.sub_dir_names dir in
    let ignored_filenames, ignored_dirnames = source_paths_to_ignore rules in
    { Source_files_and_dirs.source_filenames =
        Filename.Array.Set.diff filenames ignored_filenames
    ; source_dirs = Filename.Array.Set.diff dirnames ignored_dirnames
    }
;;

(** A directory is only allowed to be generated if its parent knows about it.
      This restriction is necessary to prevent stale artifact deletion from
      removing that directory. *)
type restriction =
  | Unrestricted
  | Restricted of Path.Unspecified.w Dir_set.t

let rec load_build_directory build_dir : Loaded.t Memo.t =
  Memo.exec (Lazy.force load_build_dir_memo) build_dir

and allowed_by_parent
      ({ Build_directory.dir; context_name = _; context_type; sub_dir = _ } as build_dir)
  : restriction Memo.t
  =
  match Build_directory.parent build_dir with
  | None -> Memo.return (Restricted Dir_set.just_the_root)
  | Some parent ->
    let subdir = Path.Build.basename dir in
    let* is_source_subdir =
      match context_type with
      | Empty -> Memo.return false
      | With_sources _ ->
        let module Source_tree = (val (Build_config.get ()).source_tree) in
        Source_tree.find_dir parent.sub_dir
        >>| (function
         | None -> false
         | Some dir -> Filename.Array.Set.mem (Source_tree.Dir.sub_dir_names dir) subdir)
    in
    if is_source_subdir
    then Memo.return Unrestricted
    else
      let+ loaded = load_build_directory parent in
      Restricted
        (match loaded with
         | Build { allowed_subdirs; _ } -> Dir_set.descend allowed_subdirs subdir
         | Under_directory_target { directory_target_ancestor } ->
           Code_error.raise
             "Load_rules.allowed_by_parent: parent is under a directory target"
             [ "dir", Path.Build.to_dyn parent.dir
             ; "subdir", Filename.to_dyn subdir
             ; "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor
             ])

and descendants_to_keep
      ({ Build_directory.dir; context_name = _; context_type; sub_dir } as build_dir)
      (build_dir_only_sub_dirs : Subdir_set.t)
      ~source_dirs
      ~rules_generated_in
      rules_produced
  =
  let+ allowed_by_parent =
    match context_type, Path.Source.parent sub_dir with
    | With_sources { internal_dirs }, Some parent
      when Path.Source.is_root parent
           && Filename.Set.mem internal_dirs (Path.Build.basename dir) ->
      Memo.return Unrestricted
    | _ -> allowed_by_parent build_dir
  and+ rules_generated_in = Memo.Lazy.force rules_generated_in in
  let allowed_grand_descendants_of_parent =
    match allowed_by_parent with
    | Unrestricted ->
      (* In this case the parent isn't going to be able to create any
           generated grand descendant directories. Rules that attempt to do
           so may run into the [allowed_by_parent] check or will be simply
           ignored. *)
      Dir_set.empty
    | Restricted restriction ->
      if not (Dir_set.here restriction)
      then
        Path.Build.Map.find (Rules.to_map rules_produced) dir
        |> Option.iter ~f:(fun rules ->
          Code_error.raise
            "Generated rules in a directory not allowed by the parent"
            [ "dir", Path.Build.to_dyn dir
            ; "rules", Rules.Dir_rules.to_dyn rules
            ; "restriction", Dir_set.to_dyn restriction
            ]);
      restriction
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
      ({ Build_directory.dir; context_name = _; context_type; sub_dir } as build_dir)
  : Loaded.t Memo.t
  =
  (* Load all the rules *)
  gen_rules build_dir
  >>= function
  | Under_directory_target { directory_target_ancestor } ->
    Memo.return (Loaded.Under_directory_target { directory_target_ancestor })
  | Normal { rules; build_dir_only_sub_dirs; directory_targets; rules_generated_in } ->
    let build_dir_only_sub_dirs =
      let from_gen_rules =
        Path.Build.Map.find build_dir_only_sub_dirs dir
        |> Option.value ~default:Subdir_set.empty
      in
      let from_root =
        match context_type, Path.Source.is_root sub_dir with
        | With_sources { internal_dirs }, true -> Subdir_set.of_set internal_dirs
        | Empty, _ | With_sources _, false -> Subdir_set.empty
      in
      Subdir_set.union from_gen_rules from_root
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
    let rules = Rules.find rules_produced dir in
    let collected = Rules.Dir_rules.consume rules in
    let rules = collected.rules in
    (* Compute the set of sources and targets promoted to the source tree that
         must not be copied to the build directory. *)
    (* Take into account the source files *)
    let* { source_filenames; source_dirs } =
      match context_type with
      | Empty -> Memo.return Source_files_and_dirs.empty
      | With_sources _ -> source_files_and_dirs ~rules sub_dir
    in
    (* Compile the rules and cleanup stale artifacts *)
    let rules =
      (* Filter out fallback rules *)
      if Filename.Array.Set.is_empty source_filenames
      then
        (* If there are no source files to copy, fallback rules are
             automatically kept *)
        rules
      else add_non_fallback_rules ~init:[] ~source_filenames rules
    in
    let* descendants_to_keep =
      descendants_to_keep
        build_dir
        build_dir_only_sub_dirs
        ~source_dirs
        ~rules_generated_in
        rules_produced
    in
    let rules_here = compile_rules ~dir ~sub_dir ~source_dirs ~source_filenames rules in
    (* Directory targets are already checked above. *)
    (match context_type with
     | Empty -> ()
     | With_sources _ ->
       if not (Subdir_set.is_empty build_dir_only_sub_dirs)
       then (
         match
           Dir_set.toplevel_subdirs (Subdir_set.to_dir_set build_dir_only_sub_dirs)
         with
         | Finite set ->
           Filename.Set.iter set ~f:(fun target_name ->
             match Filename.Map.find rules_here.by_file_targets target_name with
             | Some (Rule rule) ->
               report_rule_internal_dir_conflict target_name (Rule.loc rule)
             | Some (Source_file_copy _) | None -> ())
         | Infinite ->
           Filename.Map.iteri rules_here.by_file_targets ~f:(fun target_name target ->
             match target with
             | Rule rule -> report_rule_internal_dir_conflict target_name (Rule.loc rule)
             | Source_file_copy _ -> ())));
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

and load_build_dir_memo =
  lazy
    (Memo.create
       "load-dir"
       ~input:(module Build_directory)
       (fun build_dir ->
          Dune_trace.emit Debug (fun () ->
            Dune_trace.Event.load_dir (Path.build build_dir.dir));
          load_build_directory_exn build_dir))
;;

let load_build_dir ~dir : Loaded.t Memo.t =
  Build_directory.find dir >>= load_build_directory
;;

let lookup_alias alias =
  load_build_dir ~dir:(Alias.dir alias)
  >>| function
  | Build { aliases; _ } -> Alias.Name.Map.find aliases (Alias.name alias)
  | Under_directory_target _ -> None
;;

let parent_build_dir path =
  match Path.Build.parent path with
  | Some dir when not (Path.Build.is_root dir) -> Some dir
  | None | Some _ -> None
;;

let is_under_directory_target p =
  match parent_build_dir p with
  | None -> Memo.return false
  | Some dir ->
    Build_directory.find dir
    >>= gen_rules
    >>| (function
     | Under_directory_target _ -> true
     | Normal { directory_targets; _ } -> Path.Build.Map.mem directory_targets p)
;;

let get_target path : Loaded.File_target.t option Memo.t =
  match parent_build_dir path with
  | None ->
    let+ (_ : Build_directory.t) = Build_directory.find path in
    None
  | Some dir ->
    load_build_dir ~dir
    >>= (function
     | Build { rules_here; _ } ->
       let basename = Path.Build.basename path in
       Memo.return
         (match Filename.Map.find rules_here.by_file_targets basename with
          | Some _ as target -> target
          | None ->
            Filename.Map.find rules_here.by_directory_targets basename
            |> Option.map ~f:(fun rule -> Loaded.File_target.Rule rule))
     | Under_directory_target { directory_target_ancestor } ->
       load_build_dir ~dir:(Path.Build.parent_exn directory_target_ancestor)
       >>| (function
        | Under_directory_target _ ->
          Code_error.raise
            "Load_rules.get_target: unexpected loaded dir for directory target ancestor"
            [ "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor ]
        | Build { rules_here; _ } ->
          (match
             Path.Build.basename directory_target_ancestor
             |> Filename.Map.find rules_here.by_directory_targets
           with
           | Some rule -> Some (Loaded.File_target.Rule rule)
           | None ->
             Code_error.raise
               "Load_rules.get_target: missing rule for directory target ancestor"
               [ "path", Path.Build.to_dyn path
               ; "directory_target_ancestor", Path.Build.to_dyn directory_target_ancestor
               ])))
;;

let get_rule path =
  get_target path
  >>| function
  | Some (Rule rule) -> Some rule
  | None | Some (Source_file_copy _) -> None
;;

let get_target_exn path =
  get_target path
  >>= function
  | Some target -> Memo.return target
  | None -> no_rule_found path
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
  match parent_build_dir file with
  | None -> Memo.return No
  | Some dir ->
    load_build_dir ~dir
    >>| (function
     | Build { rules_here; _ } ->
       let basename = Path.Build.basename file in
       if Filename.Map.mem rules_here.by_file_targets basename
       then Yes File
       else if Filename.Map.mem rules_here.by_directory_targets basename
       then Yes Directory
       else No
     | Under_directory_target _ -> Under_directory_target_so_cannot_say)
;;
