open Import
open Memo.O
module Gen_rules = Build_config.Gen_rules

let install_stanza_rules ~ctx_dir ~expander (install_conf : Install_conf.t) =
  let* enabled = Expander.eval_blang expander install_conf.enabled_if in
  if not enabled
  then Memo.return ()
  else (
    let action =
      (* XXX we're evaluating these stanzas here and [Install_rules]. Seems a bit
         sad to do that *)
      let files_and_dirs =
        let expand = Expander.No_deps.expand expander ~mode:Single in
        let+ files_expanded =
          let* source_tree_root = Expander.source_tree_root expander in
          Install_entry.File.to_file_bindings_expanded
            install_conf.files
            ~expand
            ~dir:ctx_dir
            ~source_tree_root
        and+ dirs_expanded =
          Install_entry.Dir.to_file_bindings_expanded
            install_conf.dirs
            ~expand
            ~dir:ctx_dir
            ~relative_dst_path_starts_with_parent_error_when:
              `Deprecation_warning_from_3_11
        in
        List.map (files_expanded @ dirs_expanded) ~f:(fun fb ->
          File_binding.Expanded.src fb |> Path.build)
      in
      let open Action_builder.O in
      Action_builder.of_memo files_and_dirs >>= Action_builder.paths
    in
    Rules.Produce.Alias.add_deps (Alias.make Alias0.all ~dir:ctx_dir) action)
;;

module For_stanza : sig
  type ('merlin, 'cctx, 'js, 'source_dirs) t =
    { merlin : 'merlin
    ; cctx : 'cctx
    ; js : 'js
    ; source_dirs : 'source_dirs
    }

  val of_stanzas
    :  Stanza.t list
    -> cctxs:Compilation_context.t option Compilation_mode.Per_mode.t Loc.Map.t
    -> sctx:Super_context.t
    -> src_dir:Path.Local.t
    -> ctx_dir:Path.Build.t
    -> scope:Scope.t
    -> dir_contents:Dir_contents.t
    -> expander:Expander.t
    -> ( Merlin.group list
         , Compilation_context.t option Compilation_mode.Per_mode.t Loc.Map.t
         , Path.Build.t list
         , Path.Build.t list )
         t
         Memo.t
end = struct
  type ('merlin, 'cctx, 'js, 'source_dirs) t =
    { merlin : 'merlin
    ; cctx : 'cctx
    ; js : 'js
    ; source_dirs : 'source_dirs
    }

  let empty_none = { merlin = []; cctx = []; js = None; source_dirs = None }
  let empty_list = { merlin = []; cctx = Loc.Map.empty; js = []; source_dirs = [] }

  let add_map hds tl =
    List.fold_left hds ~init:tl ~f:(fun tl (loc, hd) ->
      Loc.Map.update tl loc ~f:(function
        | None ->
          Some
            (Compilation_mode.Per_mode.of_list
               ~init:None
               [ Compilation_context.for_ hd, Some hd ])
        | Some e ->
          let current = Compilation_mode.Per_mode.to_list e in
          Some
            (Compilation_mode.Per_mode.of_list
               ~init:None
               ((Compilation_context.for_ hd, Some hd)
                :: List.map current ~f:(fun (k, v) -> k, Some v)))))
  ;;

  let cons acc x =
    { merlin = List.rev_append x.merlin acc.merlin
    ; cctx = add_map x.cctx acc.cctx
    ; source_dirs =
        (match x.source_dirs with
         | None -> acc.source_dirs
         | Some source_dir -> source_dir :: acc.source_dirs)
    ; js =
        (match x.js with
         | None -> acc.js
         | Some js -> List.rev_append acc.js js)
    }
  ;;

  let rev t = { t with merlin = List.rev t.merlin; source_dirs = List.rev t.source_dirs }

  let if_available f = function
    | false -> Memo.return empty_none
    | true -> f ()
  ;;

  let with_cctx_merlin ~loc (cctx, merlin) =
    { empty_none with
      merlin = [ Merlin.group ~default:merlin ~alternatives:[] ]
    ; cctx = [ loc, cctx ]
    }
  ;;

  let if_available_buildable ~loc f = function
    | false -> Memo.return empty_none
    | true -> f () >>| with_cctx_merlin ~loc
  ;;

  (* XXX it's weird how we're handling some [enabled_if] here, and others are
     being handled directly in the stanza. *)
  let of_stanza stanza ~sctx ~src_dir ~ctx_dir ~scope ~dir_contents ~expander =
    let dir = ctx_dir in
    match Stanza.repr stanza with
    | Toplevel_stanza.T toplevel ->
      let+ () = Toplevel.Stanza.setup ~sctx ~dir ~toplevel in
      empty_none
    | Library.T lib ->
      let* enabled_if =
        Lib.DB.available_by_lib_id
          (Scope.libs scope)
          (Local (Library.to_lib_id ~src_dir lib))
      in
      if_available
        (fun () ->
           let+ cctx_merlins = Lib_rules.rules lib ~sctx ~scope ~dir_contents ~expander
           and+ () = Odoc.setup_private_library_doc_alias sctx ~scope ~dir lib in
           match cctx_merlins.ocaml, cctx_merlins.melange with
           | None, None -> empty_none
           | Some cctx_merlin, None | None, Some cctx_merlin ->
             with_cctx_merlin ~loc:lib.buildable.loc cctx_merlin
           | Some (ocaml_cctx, ocaml_merlin), Some (melange_cctx, melange_merlin) ->
             { empty_none with
               merlin =
                 [ Merlin.group ~default:ocaml_merlin ~alternatives:[ melange_merlin ] ]
             ; cctx = [ lib.buildable.loc, ocaml_cctx; lib.buildable.loc, melange_cctx ]
             })
        enabled_if
    | Foreign_library.T lib ->
      Expander.eval_blang expander lib.enabled_if
      >>= if_available (fun () ->
        let+ () = Lib_rules.foreign_rules lib ~sctx ~dir ~dir_contents ~expander in
        empty_none)
    | Executables.T exes ->
      Expander.eval_blang expander exes.enabled_if
      >>= if_available (fun () ->
        let+ () =
          Memo.Option.iter exes.install_conf ~f:(install_stanza_rules ~expander ~ctx_dir)
        and+ cctx_merlin = Exe_rules.rules exes ~sctx ~scope ~expander ~dir_contents in
        { (with_cctx_merlin ~loc:exes.buildable.loc cctx_merlin) with
          js =
            Some
              (Nonempty_list.to_list exes.names
               |> List.concat_map ~f:(fun (_, exe) ->
                 List.map Js_of_ocaml.Mode.all ~f:(fun mode ->
                   Path.Build.relative
                     dir
                     (exe ^ Filename.Extension.to_string (Js_of_ocaml.Ext.exe ~mode)))))
        })
    | Alias_conf.T alias ->
      let+ () = Simple_rules.alias sctx alias ~dir ~expander in
      empty_none
    | Tests.T tests ->
      Expander.eval_blang expander tests.exes.enabled_if
      >>= if_available_buildable ~loc:tests.exes.buildable.loc (fun () ->
        Test_rules.rules tests ~sctx ~dir ~scope ~expander ~dir_contents)
    | Copy_files.T { files = glob; _ } ->
      let+ source_dirs =
        let+ src_glob = Expander.No_deps.expand_str expander glob in
        match Filename.is_relative src_glob with
        | false -> None
        | true ->
          (match
             let error_loc = String_with_vars.loc glob in
             Simple_rules.copy_files_relative_glob ~dir:ctx_dir ~loc:error_loc src_glob
           with
           | In_source_tree s ->
             let build_dir = Super_context.context sctx |> Context.build_dir in
             Some (Path.Build.append_source build_dir (Path.Source.parent_exn s))
           | In_build_dir s -> Some (Path.Build.parent_exn s)
           | External _ -> None)
      in
      { empty_none with source_dirs }
    | Install_conf.T i ->
      let+ () = install_stanza_rules ~ctx_dir ~expander i in
      empty_none
    (* There is probably something to do with documentation stanzas, as they
       also generate install rules. *)
    | Plugin.T p ->
      let+ () = Plugin_rules.setup_rules ~sctx ~dir p in
      empty_none
    | Cinaps.T cinaps ->
      let+ () = Cinaps.gen_rules sctx cinaps ~dir ~scope in
      empty_none
    | Mdx.T mdx ->
      Expander.eval_blang expander (Mdx.enabled_if mdx)
      >>= if_available (fun () ->
        let+ () = Mdx.gen_rules ~sctx ~dir ~scope ~expander mdx in
        empty_none)
    | Melange_stanzas.Emit.T mel ->
      Expander.eval_blang expander mel.enabled_if
      >>= if_available_buildable ~loc:mel.loc (fun () ->
        Melange_rules.setup_emit_cmj_rules ~dir_contents ~scope ~sctx ~expander mel)
    | _ -> Memo.return empty_none
  ;;

  let of_stanzas stanzas ~cctxs ~sctx ~src_dir ~ctx_dir ~scope ~dir_contents ~expander =
    Memo.parallel_map
      stanzas
      ~f:(of_stanza ~sctx ~src_dir ~ctx_dir ~scope ~dir_contents ~expander)
    >>| List.fold_left ~init:{ empty_list with cctx = cctxs } ~f:cons
    >>| rev
  ;;
end

let define_all_alias ~dir ~project ~js_targets =
  let deps =
    let predicate =
      if Dune_project.explicit_js_mode project
      then Predicate_lang.true_
      else (
        List.iter js_targets ~f:(fun js_target ->
          assert (Path.Build.equal (Path.Build.parent_exn js_target) dir));
        Predicate_lang.not
          (Predicate_lang.Glob.of_string_set
             (String.Set.of_list_map js_targets ~f:(fun path ->
                Path.Build.basename path |> Filename.to_string))))
    in
    let only_generated_files = Dune_project.dune_version project >= (3, 0) in
    File_selector.of_predicate_lang ~dir:(Path.build dir) ~only_generated_files predicate
    |> Action_builder.paths_matching_unit ~loc:Loc.none
  in
  Rules.Produce.Alias.add_deps (Alias.make Alias0.all ~dir) deps
;;

let gen_rules_for_stanzas sctx dir_contents cctxs expander ~dune_file ~dir:ctx_dir =
  let gen_parser ~enabled_if ~for_ =
    Expander.eval_blang expander enabled_if
    >>= function
    | false -> Memo.return ()
    | true -> Parser_generator_rules.gen_rules sctx ~dir_contents ~dir:ctx_dir ~for_
  in
  let src_dir = Dune_file.dir dune_file in
  let* stanzas = Dune_file.stanzas dune_file
  and* scope = Scope.DB.find_by_dir ctx_dir in
  let* { For_stanza.merlin = merlins; cctx = cctxs; js = js_targets; source_dirs } =
    For_stanza.of_stanzas
      stanzas
      ~cctxs
      ~sctx
      ~src_dir
      ~ctx_dir
      ~scope
      ~dir_contents
      ~expander
  in
  let+ () =
    let more_src_dirs =
      Merlin.more_src_dirs dir_contents ~source_dirs:(ctx_dir :: source_dirs)
    in
    Memo.parallel_iter merlins ~f:(Merlin.add_rules sctx ~dir:ctx_dir ~more_src_dirs)
  and+ () =
    Memo.parallel_iter stanzas ~f:(fun stanza ->
      match Stanza.repr stanza with
      | Parser_generators.Ocamllex.T ocamllex ->
        gen_parser ~enabled_if:ocamllex.enabled_if ~for_:(Ocamllex ocamllex)
      | Parser_generators.Ocamlyacc.T ocamlyacc ->
        gen_parser ~enabled_if:ocamlyacc.enabled_if ~for_:(Ocamlyacc ocamlyacc)
      | Menhir_stanza.T m ->
        Expander.eval_blang expander m.enabled_if
        >>= (function
         | false -> Memo.return ()
         | true ->
           (* TODO(anmonteiro): support Melange *)
           let* ml_sources = Dir_contents.ml dir_contents ~for_:Ocaml in
           let { Ml_sources.Parser_generators.deps = _; targets } =
             Ml_sources.Parser_generators.modules ml_sources ~for_:(Menhir m.loc)
           in
           Memo.List.find_map
             (Module_trie.to_list_mapi targets ~f:(fun module_path (_, m) ->
                module_path, m))
             ~f:(fun (module_path, m) ->
               Ml_sources.find_origin
                 ml_sources
                 ~libs:(Scope.libs scope)
                 (Module.Source.path m)
               >>| Option.bind ~f:(fun loc ->
                 Loc.Map.find cctxs (Ml_sources.Origin.loc loc))
               >>| Option.map ~f:(fun cctx -> module_path, cctx))
           >>= (function
            | Some (module_path, cctx) ->
              let module_path, _ = Nonempty_list.destruct_last module_path in
              Menhir_rules.gen_rules
                (Option.value_exn cctx.ocaml)
                m
                ~dir:ctx_dir
                ~module_path
            | None ->
              (* This happens often when passing a [-p ...] option that hides a
                 library *)
              let file_targets =
                Module_trie.to_list_map targets ~f:(fun (_, m) ->
                  List.map (Module.Source.files m) ~f:(fun m ->
                    Module.File.path m |> Path.as_in_build_dir_exn))
                |> List.concat
              in
              Super_context.add_rule
                sctx
                ~dir:ctx_dir
                (Action_builder.fail
                   { fail =
                       (fun () ->
                         User_error.raise
                           ~loc:m.loc
                           [ Pp.text
                               "I can't determine what library/executable the files \
                                produced by this stanza are part of."
                           ])
                   }
                 |> Action_builder.with_file_targets ~file_targets)))
      | Rocq_stanza.Theory.T m ->
        Expander.eval_blang expander m.enabled_if
        >>= (function
         | false -> Memo.return ()
         | true -> Rocq_rules.setup_theory_rules ~sctx ~dir:ctx_dir ~dir_contents m)
      | Rocq_stanza.Extraction.T m ->
        Rocq_rules.setup_extraction_rules ~sctx ~dir:ctx_dir ~dir_contents m
      | Rocq_stanza.Rocqpp.T m -> Rocq_rules.setup_rocqpp_rules ~sctx ~dir:ctx_dir m
      | _ -> Memo.return ())
  and+ () =
    let project = Dune_file.project dune_file in
    define_all_alias ~dir:ctx_dir ~project ~js_targets
  in
  cctxs
;;

let gen_common_directory_rules sctx ~dir source_dir =
  let+ () = Format_rules.setup_alias sctx ~dir
  and+ () =
    (* Cram tests of mounted packages are not run. *)
    match Pkg_rules.package_of_artifact_path dir with
    | Some _ -> Memo.return ()
    | None -> Cram_rules.rules source_dir ~sctx ~dir
  and+ () = Revdep_rules.add ~sctx ~dir in
  ()
;;

let gen_rules_source_only sctx ~dir source_dir =
  Rules.collect_unit (fun () ->
    let* sctx = sctx in
    let+ () = gen_common_directory_rules sctx ~dir source_dir
    and+ () =
      define_all_alias ~dir ~js_targets:[] ~project:(Source_tree.Dir.project source_dir)
    in
    ())
;;

let gen_rules_group_part_or_root sctx dir_contents cctxs ~source_dir ~dir
  : Compilation_context.t option Compilation_mode.Per_mode.t Loc.Map.t Memo.t
  =
  let+ () = gen_common_directory_rules sctx ~dir source_dir
  and+ contexts =
    (* CR-soon rgrinberg: we shouldn't have to fetch the stanzas yet again *)
    Partitions.stanzas_in_dir dir
    >>= function
    | Some dune_file ->
      Super_context.expander sctx ~dir
      >>= gen_rules_for_stanzas sctx dir_contents cctxs ~dune_file ~dir
    | None ->
      let project = Source_tree.Dir.project source_dir in
      let+ () = define_all_alias ~dir ~js_targets:[] ~project in
      Loc.Map.empty
  in
  contexts
;;

(* Warn whenever [(name <name>)]) is missing from the [dune-project] file *)
let missing_project_name =
  Warning.make
    ~default:(fun version -> if version >= (2, 8) then `Enabled else `Disabled)
    ~name:"missing_project_name"
    ~since:(3, 11)
;;

(* Warn about duplicate dependencies in package definitions *)
let duplicate_deps =
  Warning.make ~default:(fun _ -> `Enabled) ~name:"duplicate_deps" ~since:(3, 22)
;;

(* To be called once per project, when we are generating the rules for the root
   directory of the project *)
let gen_project_rules =
  let rules sctx loaded_project =
    let* sctx = sctx in
    let project = Loaded_project.visible_project loaded_project in
    let dune_version = Dune_project.dune_version project in
    let vendored = Loaded_project.vendored_warnings loaded_project in
    let+ () = Install_rules.gen_project_rules sctx project
    and+ () = Odoc.gen_project_rules sctx project
    and+ () = Odoc_new.gen_project_rules sctx project
    and+ () = Ocaml_index.project_rule sctx project
    and+ () =
      let version = 2, 8 in
      match Dune_project.allow_approximate_merlin project with
      | None -> Memo.return ()
      | Some _ when dune_version < version -> Memo.return ()
      | Some loc ->
        let+ () = Memo.return () in
        if not vendored
        then
          Dune_lang.Syntax.Warning.deprecated_in
            ~extra_info:
              "It is useless since the Merlin configurations are not ambiguous anymore."
            loc
            Stanza.syntax
            version
            ~what:"This field"
    and+ () =
      match Dune_project_name.name (Dune_project.name project) with
      | Some _ -> Memo.return ()
      | None ->
        (match
           if dune_version >= (2, 8) && Dune_project.generate_opam_files project
           then Dune_project.file project
           else None
         with
         | None -> Memo.return ()
         | Some project_file ->
           Warning_emit.emit
             missing_project_name
             (Warning_emit.Context.project project ~vendored)
             (fun () ->
                let+ () = Memo.return () in
                let loc =
                  Loaded_project.output_path loaded_project project_file
                  |> Pkg_rules.source_location
                  |> Loc.in_file
                in
                User_message.make
                  ~loc
                  [ Pp.text
                      "Project name is not specified. Add a (name <project-name>) field \
                       to your dune-project file to make sure that $ dune subst works in \
                       release or pinned builds"
                  ]))
    and+ () =
      (* Emit warnings for duplicate dependencies in packages *)
      let packages = Dune_project.packages project in
      Dune_lang.Package.Name.Map.values packages
      |> Memo.parallel_iter ~f:(fun pkg ->
        Dune_lang.Package.duplicate_dep_warnings pkg
        |> Memo.parallel_iter ~f:(fun message ->
          Warning_emit.emit
            duplicate_deps
            (Warning_emit.Context.project project ~vendored)
            (fun () -> Memo.return message)))
    in
    ()
  in
  fun sctx loaded_project -> Rules.collect_unit (fun () -> rules sctx loaded_project)
;;

module Automatic_subdir = struct
  (* TODO Handle all of these subdirectories at the toplevel like [.topmod] *)

  (* Sub-dirs that are automatically generated in all directories. Or rather, all
     the ones that have a corresponding source directory. *)
  type t =
    | Utop
    | Bin

  let map =
    Filename.Map.of_list_exn
      [ Utop.utop_dir_basename, Utop; Artifacts.bin_dir_basename, Bin ]
  ;;

  let of_src_dir src_dir =
    match Path.Local.basename_opt src_dir with
    | None -> None
    | Some basename -> Filename.Map.find map basename
  ;;

  let subdirs components =
    match List.last components with
    | None -> Filename.Set.of_keys map
    | Some comp ->
      if Filename.Map.mem map (Filename.of_string_exn comp)
      then Filename.Set.empty
      else Filename.Set.of_keys map
  ;;

  let gen_rules ~sctx ~dir kind =
    match kind with
    | Utop -> sctx >>= Utop.setup ~dir:(Path.Build.parent_exn dir)
    | Bin ->
      let* sctx = sctx in
      Super_context.env_node sctx ~dir:(Path.Build.parent_exn dir)
      >>= Env_node.local_binaries
      >>= Memo.parallel_iter ~f:(fun t ->
        let loc = File_binding.Expanded.src_loc t in
        let src = Path.build (File_binding.Expanded.src t) in
        let dst = File_binding.Expanded.dst_path t ~dir in
        Super_context.add_rule sctx ~loc ~dir (Action_builder.symlink ~src ~dst))
  ;;
end

let has_rules ~dir subdirs f =
  let rules = Rules.collect_unit f in
  Memo.return
    (Gen_rules.make
       ~build_dir_only_sub_dirs:(Gen_rules.Build_only_sub_dirs.singleton ~dir subdirs)
       rules)
;;

let gen_rules_standalone_or_root sctx ~dir ~source_dir =
  let* sctx = sctx in
  let* standalone_or_root =
    Dir_contents.triage ~dir sctx
    >>| function
    | Group_part _ -> assert false
    | Standalone_or_root standalone_or_root -> standalone_or_root
  in
  let* () = Memo.Lazy.force Configurator_rules.force_files in
  let* rules' =
    Rules.collect_unit (fun () ->
      let* dir_contents = Dir_contents.Standalone_or_root.root standalone_or_root in
      let* cctxs =
        gen_rules_group_part_or_root sctx dir_contents Loc.Map.empty ~source_dir ~dir
      in
      Dir_contents.Standalone_or_root.subdirs standalone_or_root
      >>= Memo.parallel_iter ~f:(fun dc ->
        let source_dir = Option.value_exn (Dir_contents.source_dir dc) in
        let+ (_ : Compilation_context.t option Compilation_mode.Per_mode.t Loc.Map.t) =
          gen_rules_group_part_or_root
            sctx
            dir_contents
            cctxs
            ~source_dir
            ~dir:(Dir_contents.dir dc)
        in
        ()))
  in
  let+ rules = Dir_contents.Standalone_or_root.rules standalone_or_root in
  Rules.union rules rules'
;;

let gen_automatic_subdir_rules sctx ~dir ~nearest_src_dir ~src_dir =
  (* There is always a source dir at the root, so we can't be at the root if
     we are in this branch *)
  match
    match nearest_src_dir with
    | None -> None
    | Some _ -> Automatic_subdir.of_src_dir src_dir
  with
  | None -> Memo.return Rules.empty
  | Some kind -> Rules.collect_unit (fun () -> Automatic_subdir.gen_rules ~sctx ~dir kind)
;;

let gen_rules_regular_directory (sctx : Super_context.t Memo.t) ~src_dir ~components ~dir =
  let* dir_status = Dir_status.DB.get ~dir
  and* loaded_project = Partitions.find_loaded_project ~dir in
  let* source_tree_dir = Loaded_project.source_tree_dir loaded_project dir in
  match dir_status with
  | Lock_dir _ -> Memo.return Gen_rules.no_rules
  | dir_status ->
    let+ rules =
      let* nearest_src_dir =
        match source_tree_dir with
        | Some dir -> Memo.return (Some dir)
        | None ->
          (match Path.Build.parent dir with
           | None -> Memo.return None
           | Some parent -> Loaded_project.source_tree_dir loaded_project parent)
      in
      let+ rules =
        let+ make_rules =
          let+ directory_targets =
            Dir_status.directory_targets
              dir_status
              ~jsoo_enabled:Jsoo_rules.jsoo_enabled
              ~dir
          in
          let allowed_subdirs =
            let automatic = Automatic_subdir.subdirs components in
            let toplevel =
              match components with
              | _ :: _ -> Filename.Set.empty
              | [] ->
                (* XXX sync this list with the pattern matches above. It's quite ugly
                   we need this, we should rewrite this code to avoid this. *)
                Filename.Set.of_list
                  [ Filename.js_dir_basename
                  ; Filename.doc_dir_basename
                  ; Filename.doc_new_dir_basename
                  ; Filename.ppx_dir_basename
                  ; Filename.dune_dir_basename
                  ; Filename.topmod_dir_basename
                  ; Filename.pkg_dir_basename
                  ; Filename.of_string_exn Dune_lang.Oxcaml.parameterised_dir
                  ]
            in
            Filename.Set.union automatic toplevel
          in
          fun rules ->
            let rules =
              let+ automatic_subdir_rules =
                gen_automatic_subdir_rules sctx ~dir ~nearest_src_dir ~src_dir
              and+ project_rules =
                if Path.Build.equal dir (Loaded_project.output_root loaded_project)
                then gen_project_rules sctx loaded_project
                else Memo.return Rules.empty
              and+ compile_commands_rules =
                let build_dir = Loaded_project.build_dir loaded_project in
                if Path.Build.equal dir build_dir
                then
                  let* sctx = sctx in
                  if Context.merlin (Super_context.context sctx)
                  then Rules.collect_unit (fun () -> Compile_commands.setup_aliases sctx)
                  else Memo.return Rules.empty
                else Memo.return Rules.empty
              and+ rules = rules in
              Rules.union
                (Rules.union
                   (Rules.union project_rules automatic_subdir_rules)
                   compile_commands_rules)
                rules
            in
            Gen_rules.Rules.create
              ~build_dir_only_sub_dirs:
                (Gen_rules.Build_only_sub_dirs.singleton
                   ~dir
                   (Subdir_set.of_set allowed_subdirs))
              ~directory_targets
              rules
        in
        match dir_status with
        | Lock_dir _ -> Gen_rules.no_rules
        | Source_only source_dir ->
          Gen_rules.Rules (make_rules (gen_rules_source_only sctx ~dir source_dir))
        | Generated | Is_component_of_a_group_but_not_the_root _ ->
          Gen_rules.Redirect_to_parent (make_rules (Memo.return Rules.empty))
        | Standalone (source_dir, _) | Group_root { source_dir; _ } ->
          Gen_rules.Rules
            (make_rules (gen_rules_standalone_or_root sctx ~dir ~source_dir))
      in
      let opam_rules =
        Opam_create.gen_rules
          sctx
          ~dir
          ~loaded_project:(Option.map nearest_src_dir ~f:(fun _ -> loaded_project))
          ~src_dir
      in
      Gen_rules.combine opam_rules rules
    and+ melange_rules = Melange_rules.setup_emit_js_rules sctx ~dir in
    Gen_rules.combine melange_rules rules
;;

(* Once [gen_rules] has decided what to do with the directory, it should end
   with [has_rules] or [Gen_rules.Redirect_to_parent] *)
let gen_rules ctx sctx ~dir components : Gen_rules.t Memo.t =
  match components with
  | ".js" :: rest ->
    has_rules
      ~dir
      (match rest with
       | [] | [ _ ] -> Subdir_set.all
       | [ _; ".runtime" ] -> Subdir_set.all
       | _ -> Subdir_set.empty)
      (fun () ->
         (* XXX the use of the super context is dubious here. We're using it to
           take into account the env stanza. But really, these are internal
           libraries that are being compiled and user settings should be
           ignored. *)
         let* sctx = sctx in
         Jsoo_rules.setup_separate_compilation_rules sctx rest)
  | "_doc" :: rest ->
    let* sctx = sctx in
    Odoc.gen_rules sctx rest ~dir
  | "_doc_new" :: rest ->
    let* sctx = sctx in
    Odoc_new.gen_rules sctx rest ~dir
  | ".topmod" :: comps ->
    has_rules
      ~dir
      (match comps with
       | [] -> Subdir_set.all
       | _ -> Subdir_set.empty)
      (fun () ->
         let* sctx = sctx in
         Top_module.gen_rules sctx ~dir ~comps)
  | ".ppx" :: rest ->
    has_rules
      ~dir
      (match rest with
       | [] -> Subdir_set.all
       | _ -> Subdir_set.empty)
      (fun () ->
         let* sctx = sctx in
         Pp_spec_rules.gen_rules sctx rest)
  | [ ".dune" ] ->
    has_rules ~dir Subdir_set.empty (fun () ->
      let+ () = Configurator_rules.gen_rules ctx
      and+ () = Compile_commands.gen_rules sctx ~dir in
      ())
  | parameterised_dir :: rest
    when String.equal parameterised_dir Dune_lang.Oxcaml.parameterised_dir ->
    let* sctx = sctx in
    Parameterised_rules.gen_rules ~sctx ~dir rest
  | _ ->
    Jsoo_archive_rules.lib_archive_rules_for_dir ~dir
    >>= (function
     | Jsoo_archive_rules.Not_found ->
       let src_dir = Dune_project.dir_in_context dir in
       gen_rules_regular_directory sctx ~src_dir ~components ~dir
     | Jsoo_archive_rules.Root -> Gen_rules.make_empty ~dir Subdir_set.all |> Memo.return
     | Jsoo_archive_rules.Rules rules -> Gen_rules.make (Memo.return rules) |> Memo.return)
;;

let with_context ctx ~f =
  Super_context.find ctx
  >>= function
  | None -> Memo.return Gen_rules.Unknown_context
  | Some ctx -> f ctx
;;

let analyze_private_context_path components =
  match components with
  | [] -> Memo.return `Root
  | ctx :: components ->
    (match Context_name.of_string_opt ctx with
     | None -> Memo.return `Invalid_context
     | Some ctx ->
       Per_context.valid ctx
       >>| (function
        | true -> `Valid (ctx, components)
        | false when Context_name.is_default ctx -> `Shared_locks components
        | false -> `Invalid_context))
;;

let private_context ~dir components _ctx =
  analyze_private_context_path components
  >>= function
  | `Invalid_context -> Memo.return Gen_rules.Unknown_context
  | `Shared_locks components -> Lock_rules.setup_rules ~dir ~components
  | `Valid (_, ".binaries" :: rest) -> Memo.return (Bin_layout.gen_rules ~dir rest)
  | `Valid (ctx, ".packages" :: rest) -> Install_layout.gen_rules ctx ~dir rest
  | `Valid (ctx, ".dune-source" :: rest) ->
    Pkg_rules.gen_prepared_source_rules ctx ~dir rest
  | `Valid (ctx, components) ->
    let+ lock_rules = Lock_rules.setup_rules ~dir ~components
    and+ pkg_rules = Pkg_rules.setup_rules ctx ~dir ~components in
    let layout_roots =
      match components with
      | [] ->
        Gen_rules.make_empty
          ~dir
          (Subdir_set.of_list
             [ Filename.of_string_exn ".packages"
             ; Filename.of_string_exn ".binaries"
             ; Filename.of_string_exn ".dune-source"
             ])
      | _ -> Gen_rules.no_rules
    in
    Gen_rules.combine layout_roots (Gen_rules.combine lock_rules pkg_rules)
  | `Root ->
    let+ contexts = Per_context.list () in
    (* Lock directories use shared storage under [default], independently of
       the workspace's build contexts. *)
    let contexts =
      Context_name.Set.of_list (Context_name.default :: contexts)
      |> Context_name.Set.to_list
    in
    let build_dir_only_sub_dirs =
      Gen_rules.Build_only_sub_dirs.singleton
        ~dir
        (Subdir_set.of_list (List.rev_map contexts ~f:Context_name.to_filename))
    in
    Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty)
;;

(* Rules for locked packages built by their recipe. *)
let gen_opam_package_rules context ~dir candidate rest =
  let open Build_config.Gen_rules in
  let name = Pkg_rules.Candidate.name candidate in
  match rest with
  | _ :: _ -> Memo.return no_rules
  | [] ->
    let target_dir = Pkg_rules.candidate_paths candidate |> Pkg_rules.Paths.target_dir in
    let rules =
      Dune_engine.Rules.collect_unit (fun () ->
        let* () =
          Dune_engine.Rules.Produce.Alias.add_deps
            (Alias.make Alias0.all ~dir)
            (Action_builder.path (Path.build target_dir))
        in
        let dependencies = Package_layout.materialize_dependencies context name in
        Pkg_rules.gen_mounted_rule context candidate ~dependencies)
    in
    Memo.return
      (Rules
         (Rules.create
            ~directory_targets:(Path.Build.Map.singleton target_dir Loc.none)
            rules))
;;

let raise_on_lock_dir_out_of_sync =
  Per_context.create_by_name ~name:"check-lock-dir" (fun ctx ->
    Memo.lazy_ ~name:"check-lock-dir" (fun () ->
      let* lock_dir_available = Lock_dir.lock_dir_active ctx in
      if lock_dir_available
      then (
        let* path, lock_dir = Lock_dir.get_with_path ctx >>| User_error.ok_exn in
        let+ packages = Dune_load.packages () in
        Dune_pkg.Lock_dir.check_dependencies
          lock_dir
          ~lock_dir_path:path
          ~local_packages:packages
        |> User_error.ok_exn;
        Dune_pkg.Package_universe.check_package_names
          lock_dir
          ~local_packages:(Package.Name.Map.map packages ~f:Package.loc);
        let local_packages =
          Dune_lang.Package.Name.Map.map packages ~f:Dune_pkg.Local_package.of_package
        in
        match Dune_pkg.Package_universe.up_to_date local_packages lock_dir with
        | `Valid -> ()
        | `Invalid ->
          let source_path = Dune_pkg.Lock_dir.in_source_tree path in
          let loc_path = Path.source source_path in
          let loc = Loc.in_file (Path.relative loc_path "lock.dune") in
          let hints = Pp.[ text "run dune pkg lock" ] in
          User_error.raise
            ~loc
            ~hints
            [ Pp.text "The lock dir is not in sync with your dune-project" ])
      else Memo.return ())
    |> Memo.Lazy.force)
  |> Staged.unstage
;;

let gen_rules ctx ~dir components =
  if Context_name.equal ctx Install.Context.install_context.name
  then (
    match components with
    | [] ->
      let+ build_dir_only_sub_dirs =
        let+ context_dirs =
          let+ workspace = Workspace.workspace () in
          Workspace.build_contexts workspace
          |> List.map ~f:(fun (ctx : Build_context.t) ->
            Context_name.to_filename ctx.name)
          |> Subdir_set.of_list
        in
        Gen_rules.Build_only_sub_dirs.singleton ~dir context_dirs
      in
      Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty)
    | ctx :: _ ->
      let ctx = Context_name.of_string ctx in
      with_context ctx ~f:(fun sctx ->
        let+ subdirs, rules = Install_rules.symlink_rules sctx ~dir in
        let directory_targets = Rules.directory_targets rules in
        Gen_rules.make
          ~build_dir_only_sub_dirs:(Gen_rules.Build_only_sub_dirs.singleton ~dir subdirs)
          ~directory_targets
          (Memo.return rules)))
  else if Context_name.equal ctx Private_context.t.name
  then private_context ~dir components ctx
  else if Context_name.equal ctx Fetch_rules.context.name
  then Fetch_rules.gen_rules components
  else
    (* Mounted packages are reached without going through the context root, so
       the lock directory is checked against the workspace here, before any
       of them is loaded. *)
    let* () = raise_on_lock_dir_out_of_sync ctx in
    match components with
    | ".pkg" :: name :: rest ->
      let* locked = Pkg_rules.find_locked ctx (Package.Name.of_string name) in
      (match locked with
       | Some (_, `Dune _) -> gen_rules ctx (Super_context.find_exn ctx) ~dir rest
       | None -> Memo.return Gen_rules.no_rules
       | Some (candidate, `Opam) -> gen_opam_package_rules ctx ~dir candidate rest)
    | [ ".pkg" ] ->
      let+ locked = Pkg_rules.dependencies ctx in
      Package.Name.Map.keys locked
      |> List.map ~f:(fun name -> Package.Name.to_string name |> Filename.of_string_exn)
      |> Subdir_set.of_list
      |> Gen_rules.make_empty ~dir
    | _ ->
      let gen_pkg_alias_rule = Pkg_rules.setup_pkg_install_alias ~dir ctx in
      let+ sctx_rules = gen_rules ctx (Super_context.find_exn ctx) ~dir components in
      Gen_rules.combine sctx_rules gen_pkg_alias_rule
;;

let () =
  Fdecl.set Expander.resolve_pkg_install_file
  @@ fun ~loc context_name ~pkg ~section ~file ->
  let open Memo.O in
  let* sctx = Super_context.find_exn context_name in
  Install_rules.resolve_package_install_file sctx ~loc ~pkg ~section ~file
;;

module Engine_source_tree = struct
  module Dir = struct
    type t =
      | Tree of Source_tree.Dir.t
      | Recipe_source of
          { backing : Source_tree_file.Backing.t
          ; files : Filename.Array.Set.t
          ; dirs : Filename.Array.Set.t
          }

    let filenames = function
      | Tree dir -> Source_tree.Dir.filenames dir
      | Recipe_source { files; _ } -> files
    ;;

    let sub_dir_names = function
      | Tree dir -> Source_tree.Dir.sub_dir_names dir
      | Recipe_source { dirs; _ } -> dirs
    ;;

    let copy_action t filename dst =
      let copy src = Some (Action_builder.copy ~src ~dst).build in
      match t with
      | Tree dir ->
        let file = Source_tree.Dir.file dir filename in
        (match Source_tree_file.File.as_workspace file with
         | Some (_ : Path.Source.t) -> None
         | None -> copy (Source_tree_file.File.backing_path file))
      | Recipe_source { backing; _ } ->
        copy
          (Source_tree_file.Backing.relative_fname backing filename
           |> Source_tree_file.Backing.path)
    ;;
  end

  let find_dir path =
    Source_tree.find_dir path >>| Option.map ~f:(fun dir -> Dir.Tree dir)
  ;;

  (* The sources of a package built by its recipe are copied into its mount
     without being read as a dune project. *)
  let recipe_source context candidate components =
    let name = Pkg_rules.Candidate.name candidate in
    Pkg_rules.mount_backing context name
    >>= function
    | None -> Memo.return None
    | Some root ->
      Source_tree_file.Backing.find_dir root components
      >>| (function
       | Error error ->
         Source_tree_file.Backing.unreadable
           ~loc:(Pkg_rules.Candidate.source_loc candidate)
           root
           error
       | Ok inventory ->
         Option.map inventory ~f:(fun (files, dirs) ->
           let backing =
             List.fold_left
               components
               ~init:root
               ~f:Source_tree_file.Backing.relative_fname
           in
           Dir.Recipe_source { backing; files; dirs }))
  ;;

  let find_mounted_dir context name path ~in_mount =
    Pkg_rules.find_locked context (Package.Name.of_string (Filename.to_string name))
    >>= function
    | None -> Memo.return None
    | Some (_, `Dune tree) ->
      Source_tree.Dir.find_dir tree (Path.Source.to_local path)
      >>| Option.map ~f:(fun dir -> Dir.Tree dir)
    | Some (candidate, `Opam) ->
      recipe_source context candidate (Path.Local.explode in_mount)
  ;;

  let find_build_dir context path =
    match Path.Source.split_first_component path with
    | Some (pkg, rest) when Filename.equal pkg Filename.pkg_dir_basename ->
      (match Path.Local.split_first_component rest with
       | None -> Memo.return None
       | Some (name, in_mount) ->
         let* workspace = Workspace.workspace () in
         if
           List.exists
             (Workspace.build_contexts workspace)
             ~f:(fun { Build_context.name; build_dir = _ } ->
               Context_name.equal name context)
         then find_mounted_dir context name path ~in_mount
         else Memo.return None)
    | _ -> find_dir path
  ;;
end
