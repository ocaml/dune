open Import
open Memo.O

let template_file = Path.extend_basename ~suffix:Filename.template

let build_path ~build_dir pkg =
  let opam_path = Path.Build.append_source build_dir (Package.opam_file pkg) in
  match Package.has_opam_file pkg with
  | Generated_with_diff -> Path.Build.extend_basename opam_path ~suffix:Filename.generated
  | Exists _ | Generated -> opam_path
;;

let opam_template ~opam_path =
  let open Action_builder.O in
  let opam_template_path = template_file opam_path in
  Action_builder.if_file_exists
    opam_template_path
    ~then_:
      (let+ contents = Action_builder.contents opam_template_path in
       Some (opam_template_path, contents))
    ~else_:(Action_builder.return None)
;;

let add_alias_rule (ctx : Build_context.t) ~profile ~project ~pkg =
  let build_dir = ctx.build_dir in
  let dir = Path.Build.append_source build_dir (Dune_project.root project) in
  let source_opam_path = Package.opam_file pkg |> Path.source in
  let opam_path = Path.Build.append_source build_dir (Package.opam_file pkg) in
  let generated_opam_path = build_path ~build_dir pkg in
  let opam_alias = Alias.make Alias0.opam ~dir in
  let* use_source_opam =
    if Profile.is_release profile
    then Build_system.file_exists source_opam_path
    else Memo.return false
  in
  let aliases = [ Alias.make Alias0.install ~dir; Alias.make Alias0.runtest ~dir ] in
  let* () =
    let deps =
      if use_source_opam
      then Action_builder.return ()
      else Action_builder.path (Path.build generated_opam_path)
    in
    Rules.Produce.Alias.add_deps opam_alias deps
  in
  let* () =
    match Package.has_opam_file pkg with
    | Generated_with_diff when not use_source_opam ->
      Rules.Produce.Alias.add_action
        [ opam_alias ]
        ~loc:(Loc.in_file source_opam_path)
        (let open Action_builder.O in
         let+ () = Action_builder.path (Path.build generated_opam_path)
         and+ () =
           Action_builder.if_file_exists
             source_opam_path
             ~then_:(Action_builder.path (Path.build opam_path))
             ~else_:(Action_builder.return ())
         in
         Action.diff (Path.build opam_path) generated_opam_path
         |> Action.Full.make
         |> Action.Full.add_sandbox Sandbox_config.needs_sandboxing)
    | Exists _ | Generated | Generated_with_diff -> Memo.return ()
  in
  Memo.parallel_iter aliases ~f:(fun alias ->
    Rules.Produce.Alias.add_deps alias (Action_builder.dep (Dep.alias opam_alias)))
;;

let add_opam_file_rule sctx ~project ~pkg =
  let build_dir = Super_context.context sctx |> Context.build_dir in
  let opam_path = Path.Build.append_source build_dir (Package.opam_file pkg) in
  let generated_opam_path = build_path ~build_dir pkg in
  let opam_rule =
    let open Action_builder.O in
    (let+ template = opam_template ~opam_path:(Path.build opam_path) in
     Dune_pkg.Opam_create.generate project pkg ~template)
    |> Action_builder.write_file_dyn generated_opam_path
  in
  let dir = Path.Build.append_source build_dir (Dune_project.root project) in
  match Package.has_opam_file pkg with
  | Generated_with_diff ->
    let* () = Super_context.add_rule sctx ~dir opam_rule in
    let visible_opam_rule =
      Action_builder.copy ~src:(Path.build generated_opam_path) ~dst:opam_path
    in
    Super_context.add_rule sctx ~mode:Fallback ~dir visible_opam_rule
  | Exists _ | Generated ->
    let mode = Rule.Mode.Promote { lifetime = Unlimited; into = None; only = None } in
    Super_context.add_rule sctx ~mode ~dir opam_rule
;;

let packages project ~vendored =
  Dune_project.including_hidden_packages project
  |> Only_packages.Clflags.filter_packages ~vendored
;;

let add_opam_file_rules sctx project ~vendored =
  Memo.when_ (Dune_project.generate_opam_files project) (fun () ->
    let packages = packages project ~vendored in
    Memo.parallel_iter_seq
      (Dune_lang.Package_name.Map.to_seq packages)
      ~f:(fun (_name, (pkg : Package.t)) -> add_opam_file_rule sctx ~project ~pkg))
;;

let add_rules sctx project ~vendored =
  Memo.when_ (Dune_project.generate_opam_files project) (fun () ->
    let context = Super_context.context sctx in
    let packages = packages project ~vendored in
    Memo.parallel_iter_seq
      (Dune_lang.Package_name.Map.to_seq packages)
      ~f:(fun (_name, (pkg : Package.t)) ->
        let* () =
          add_alias_rule
            (Context.build_context context)
            ~profile:(Context.profile context)
            ~project
            ~pkg
        in
        match Dune_project.opam_file_location project with
        | `Inside_opam_directory -> Memo.return ()
        | `Relative_to_project -> add_opam_file_rule sctx ~project ~pkg))
;;

module Gen_rules = Build_config.Gen_rules

let gen_rules sctx ~dir ~nearest_src_dir ~src_dir =
  match nearest_src_dir with
  | None -> Gen_rules.no_rules
  | Some nearest_src_dir ->
    let project = Source_tree.Dir.project nearest_src_dir in
    let project_root = Dune_project.root project in
    (match Path.Source.is_descendant src_dir ~of_:project_root with
     | false -> Gen_rules.no_rules
     | true ->
       let project_root = Dune_project.root project in
       let project_rules = Path.Source.equal project_root src_dir in
       let opam_file_location = Dune_project.opam_file_location project in
       let opam_dir = "opam" in
       let inside_generated_opam_directory =
         match opam_file_location with
         | `Inside_opam_directory ->
           Path.Source.equal src_dir (Path.Source.relative project_root opam_dir)
         | `Relative_to_project -> false
       in
       if (not inside_generated_opam_directory) && not project_rules
       then Gen_rules.no_rules
       else (
         let allowed_subdirs =
           match opam_file_location with
           | `Inside_opam_directory when project_rules ->
             Filename.Set.singleton Filename.opam
           | `Relative_to_project | `Inside_opam_directory -> Filename.Set.empty
         in
         let vendored = Source_tree.Dir.status nearest_src_dir = Vendored in
         let rules =
           Rules.collect_unit (fun () ->
             let* sctx = sctx in
             let+ () =
               if project_rules then add_rules sctx project ~vendored else Memo.return ()
             and+ () =
               if inside_generated_opam_directory
               then add_opam_file_rules sctx project ~vendored
               else Memo.return ()
             in
             ())
         in
         Gen_rules.make
           ~build_dir_only_sub_dirs:
             (Gen_rules.Build_only_sub_dirs.singleton
                ~dir
                (Subdir_set.of_set allowed_subdirs))
           rules))
;;
