open Import
open Memo.O

module Output_kind = struct
  type t =
    | Private_library_or_emit of Path.Build.t
    | Public_library of
        { lib_dir : Path.t
        ; target_dir : Path.Build.t
        ; output_dir : Path.Local.t
        }

  let[@ocaml.warning "-32"] to_dyn t =
    match t with
    | Private_library_or_emit dir ->
      Dyn.variant "Private_library_or_emit" [ Path.Build.to_dyn dir ]
    | Public_library { lib_dir; output_dir; target_dir } ->
      Dyn.variant
        "Public_library"
        [ Dyn.record
            [ "lib_dir", Path.to_dyn lib_dir
            ; "output_dir", Path.Local.to_dyn output_dir
            ; "target_dir", Path.Build.to_dyn target_dir
            ]
        ]
  ;;

  let output_path t src =
    match t with
    | Public_library { lib_dir; target_dir; output_dir } ->
      let output_dir = Path.Build.append_local target_dir output_dir in
      if Path.equal lib_dir src
      then output_dir
      else (
        let src = Path.drop_prefix_exn src ~prefix:lib_dir in
        Path.Build.append_local output_dir src)
    | Private_library_or_emit target_dir ->
      let src = Path.as_in_build_dir_exn src |> Path.Build.drop_build_context_exn in
      Path.Build.append_source target_dir src
  ;;

  let target_dir = function
    | Private_library_or_emit target_dir | Public_library { target_dir; _ } -> target_dir
  ;;
end

let setup_melange_sources_copy_rules ~sctx ~dir ~preprocess modules =
  let mods = Modules.fold_user_written modules ~init:[] ~f:List.cons in
  let context = Super_context.context sctx in
  Memo.parallel_iter mods ~f:(fun m ->
    (* use the original path to set up the correct symlinks *)
    List.combine (Module.sources_without_pp m) (Module.sources m)
    |> Memo.parallel_iter ~f:(fun (src, dst) ->
      let dst =
        let src_in_lib = Path.drop_prefix_exn dst ~prefix:(Path.build dir) in
        Path.Build.append_local dir src_in_lib
      in
      match Path.equal src (Path.build dst) with
      | true -> Memo.return ()
      | false ->
        let builder =
          match Preprocess.Per_module.find (Module.path m) preprocess with
          | Pps { staged = false; _ } ->
            (* Non-staged PPX preprocessing receives [-loc-filename] separately,
               so adding a line directive here would shift diagnostics twice. *)
            Action_builder.copy ~src ~dst
          | No_preprocessing | Future_syntax _ | Action _ | Pps { staged = true; _ } ->
            Copy_line_directive.builder context ~src ~dst
        in
        Super_context.add_rule sctx ~dir builder))
;;

let output_of_lib =
  let public_lib ~info ~target_dir lib_name =
    Output_kind.Public_library
      { lib_dir = Lib_info.src_dir info
      ; target_dir
      ; output_dir =
          Path.Local.relative
            (Path.Local.of_string "node_modules")
            (Lib_name.to_string lib_name)
      }
  in
  fun ~target_dir ~info lib ->
    match Lib_info.status info with
    | Private (_, None) -> Output_kind.Private_library_or_emit target_dir
    | Private (_, Some pkg) ->
      public_lib
        ~info
        ~target_dir
        (Lib_name.mangled (Package.name pkg) (Lib_name.to_local_exn (Lib.name lib)))
    | Installed _ | Installed_private _ | Public _ ->
      public_lib ~info ~target_dir (Lib_info.name info)
;;

let js_outputs_of_module ~module_systems ~output m =
  let dst_dir =
    let src_dir =
      Module.source m ~ml_kind:Impl
      |> Option.value_exn
      |> Module.File.original_path
      |> Path.parent_exn
    in
    Output_kind.output_path output src_dir
  in
  let basename = Module_compilation.melange_js_basename m in
  Nonempty_list.to_list_map module_systems ~f:(fun (module_system, js_ext) ->
    let basename = Filename.add_extension basename js_ext in
    module_system, Path.Build.relative_fname dst_dir basename)
;;

let instrument_preprocess ~scope preprocess =
  Instrumentation.with_instrumentation
    preprocess
    ~instrumentation_backend:(Lib.DB.instrumentation_backend (Scope.libs scope))
  |> Resolve.Memo.read_memo
;;

let modules_in_obj_dir ~sctx ~scope ~preprocess modules =
  let* version =
    let+ ocaml = Context.ocaml (Super_context.context sctx) in
    ocaml.version
  and* preprocess = instrument_preprocess ~scope preprocess in
  Pp_spec.pped_modules preprocess version modules
;;

let has_staged_pps preprocess =
  Module_reference.Per_item.exists preprocess ~f:(function
    | Preprocess.Pps { staged; _ } -> staged
    | No_preprocessing | Action _ | Future_syntax _ -> false)
;;

let modules_with_staged_pps ~sctx ~dir ~scope kind modules =
  let* expander = Super_context.expander sctx ~dir in
  (* The compilation directory owns these rules. Retain its preprocessing
     configuration without registering the rules again in the emit directory. *)
  let+ (modules, _), _ =
    Rules.collect (fun () ->
      Buildable_rules.modules_rules
        sctx
        kind
        expander
        ~dir
        scope
        modules
        ~for_:Compilation_mode.Melange)
  in
  modules
;;

let emit_modules_and_obj_dir ~dir_contents ~scope (mel : Melange_stanzas.Emit.t) =
  Dir_contents.ml dir_contents ~for_:Compilation_mode.Melange
  >>= Ml_sources.modules_and_obj_dir
        ~libs:(Scope.libs scope)
        ~for_:(Exe_target (Melange_stanzas.Emit.exe_target mel))
;;

let add_rule sctx ?mode ?loc ~dir build =
  Super_context.add_rule
    sctx
    ?mode
    ?loc
    ~dir
    (Action_builder.With_targets.map
       build
       ~f:(Action.Full.add_can_go_in_shared_cache true))
;;

let for_ = Compilation_mode.Melange

let impl_only_modules_defined_in_this_lib ~sctx ~scope ~info lib =
  match Lib_info.modules info ~for_ with
  | External None ->
    User_error.raise
      [ Pp.textf
          "The library %s was not compiled with Dune or it was compiled with Dune but \
           published with a META template. Such libraries are not compatible with \
           melange support"
          (Lib.name lib |> Lib_name.to_string)
      ]
  | External (Some modules) ->
    Memo.return
      ( modules
      , (Modules.With_vlib.split_by_lib modules).impl
        |> List.filter ~f:(Module.has ~ml_kind:Impl) )
  | Local ->
    let lib = Lib.Local.of_lib_exn lib in
    let+ modules =
      let* modules = Dir_contents.modules_of_local_lib sctx lib ~for_ in
      let preprocess = Lib_info.preprocess info ~for_ in
      let+ modules =
        if has_staged_pps preprocess
        then (
          let dir = Lib_info.src_dir info |> Path.as_in_build_dir_exn in
          let* scope = Scope.DB.find_by_dir dir in
          let* stanzas =
            Dune_load.stanzas_in_dir dir
            >>= function
            | None -> Memo.return []
            | Some dune_file -> Dune_file.find_stanzas dune_file Library.key
          in
          let lib_id = Lib_info.lib_id info |> Lib_id.to_local_exn in
          let src_dir = Path.Build.drop_build_context_exn dir in
          let library =
            List.find stanzas ~f:(fun library ->
              Lib_id.Local.equal (Library.to_lib_id ~src_dir library) lib_id)
          in
          match library with
          | None ->
            Code_error.raise
              "missing local library stanza"
              [ "lib_id", Lib_id.Local.to_dyn lib_id ]
          | Some library ->
            modules_with_staged_pps
              ~sctx
              ~dir
              ~scope
              (Library (library.buildable, snd library.name))
              modules)
        else modules_in_obj_dir ~sctx ~scope ~preprocess modules
      in
      Modules.With_vlib.modules modules
    in
    let () =
      let modes = Lib_info.modes info in
      match modes.melange with
      | false ->
        let lib_name = Lib_name.to_string (Lib_info.name info) in
        User_error.raise
          ~loc:(Lib_info.loc info)
          [ Pp.textf
              "The library `%s` was added as a dependency of a `melange.emit` stanza, \
               but this library is not compatible with Melange. To fix this, add \
               `melange` to the `modes` field of the library `%s`."
              lib_name
              lib_name
          ]
      | true -> ()
    in
    let impl_only =
      Modules.With_vlib.fold_no_vlib_with_aliases
        modules
        ~init:[]
        ~normal:(fun m acc -> if Module.has m ~ml_kind:Impl then m :: acc else acc)
        ~alias:(fun _m acc -> acc)
    in
    modules, impl_only
;;

let cmj_includes =
  let cmj_glob = Glob.of_string_exn Loc.none "*.cmj" in
  fun ~(requires_link : Lib.t list Resolve.t) ~scope lib_config ->
    let project = Scope.project scope in
    let deps_of_lib lib =
      let info = Lib.info lib in
      let obj_dir = Lib_info.obj_dir info in
      let dir = Obj_dir.melange_dir obj_dir in
      Dep.file_selector @@ File_selector.of_glob ~dir cmj_glob
    in
    Command.Args.memo
    @@ Resolve.args
    @@
    let open Resolve.O in
    let+ requires_link = requires_link in
    let deps = Dep.Set.of_list_map requires_link ~f:deps_of_lib in
    Command.Args.S
      [ Lib_flags.L.melange_emission_include_flags ~project requires_link lib_config
      ; Hidden_deps deps
      ]
;;

let make_same_lib_emission_deps =
  let melange_cross_module_opt_enabled flags =
    (* TODO(anmonteiro): cross-module-optimization could be a stanza field, eventually enabled by default *)
    List.fold_left flags ~init:false ~f:(fun enabled flag ->
      match flag with
      | "--mel-cross-module-opt" | "-mel-cross-module-opt" -> true
      | "--mel-no-cross-module-opt" | "-mel-no-cross-module-opt" -> false
      | _ -> enabled)
  in
  let impl_dep_graph ~sctx ~dir ~obj_dir ~modules =
    let per_module =
      Modules.With_vlib.obj_map modules
      |> Module_name.Unique.Map.mapi ~f:(fun _ sourced_module ->
        let module_ = Modules.Sourced_module.to_module sourced_module in
        Dep_rules.read_immediate_deps_of
          ~sandbox:Compilation_mode.default_sandbox
          ~sctx
          ~obj_dir
          ~modules
          ~ml_kind:Impl
          module_)
    in
    Dep_graph.make ~dir ~per_module
  in
  let deps_of_closure ~obj_dir ~kind modules =
    let modules = Obj_dir.Module.L.cm_files obj_dir modules ~kind:(Melange kind) in
    Dep.Set.of_files modules
  in
  let deps_of_xopt_closure ~obj_dir modules =
    let cmj = deps_of_closure ~obj_dir ~kind:Cmj modules in
    let cmi = deps_of_closure ~obj_dir ~kind:Cmi modules in
    Dep.Set.union cmi cmj
  in
  fun ~sctx ~obj_dir ~modules ~(compile_flags : Ocaml_flags.t) ->
    let dir = Obj_dir.dir obj_dir in
    let xopt_enabled =
      Ocaml_flags.get compile_flags Melange
      |> Action_builder.map ~f:melange_cross_module_opt_enabled
    in
    let dep_graph = impl_dep_graph ~sctx ~dir ~obj_dir ~modules in
    let intf_deps =
      Dep_rules.read_deps_of
        ~sandbox:Compilation_mode.default_sandbox
        ~sctx
        ~obj_dir
        ~modules
        ~impl:Virtual_rules.no_implements
        ~dir
        ~for_
        ~ml_kind:Intf
    in
    fun module_ ->
      let open Action_builder.O in
      xopt_enabled
      >>= function
      | true ->
        let* intf_deps = intf_deps module_ in
        (* Cross-module optimization follows implementation artifacts, but the
           initial reachability also comes from the emitted module's interface
           dependencies. Seed the implementation graph with that interface
           closure so wrappers such as [Stdlib] stay visible to the emitter. *)
        Dep_graph.top_closed_implementations dep_graph (module_ :: intf_deps)
        |> Action_builder.map ~f:(deps_of_xopt_closure ~obj_dir)
      | false ->
        (* Emission reads same-library implementation artifacts recursively.
           Compilation dependencies collapse transitive edges through interfaces
           when a dependency has an [.mli], which is insufficient for JS
           emission. Follow the implementation dependency graph directly
           instead. *)
        let stdlib_aliases =
          Modules.With_vlib.alias_for modules module_
          |> List.filter ~f:(Modules.With_vlib.is_stdlib_alias modules)
        in
        Dep_graph.top_closed_implementations dep_graph [ module_ ]
        |> Action_builder.map ~f:(fun deps ->
          deps_of_closure ~obj_dir ~kind:Cmj (stdlib_aliases @ deps))
;;

let make_external_lib_emission_deps =
  let obj_glob = Glob.of_string_exn Loc.none "*{.cmi,.cmj}" in
  fun ~obj_dir ->
    let deps =
      Obj_dir.all_obj_dirs obj_dir ~mode:Melange
      |> Dep.Set.of_list_map ~f:(fun dir ->
        Dep.file_selector (File_selector.of_glob ~dir obj_glob))
    in
    fun _module_ -> Action_builder.return deps
;;

let compile_info ~scope (mel : Melange_stanzas.Emit.t) =
  let dune_version = Scope.project scope |> Dune_project.dune_version in
  let+ pps =
    instrument_preprocess ~scope mel.preprocess.config >>| Preprocess.Per_module.pps
  in
  let libraries =
    match mel.emit_stdlib with
    | false -> mel.libraries
    | true ->
      let builtin_melange_dep = Lib_dep.Direct (mel.loc, Lib_name.of_string "melange") in
      builtin_melange_dep :: mel.libraries
  in
  Lib.DB.resolve_user_written_deps
    (Scope.libs scope)
    (Melange_stanzas.Emit.exe_target mel)
    ~allow_overlaps:mel.allow_overlapping_dependencies
    ~forbidden_libraries:[]
    libraries
    ~allow_unused_libraries:[]
    ~pps
    ~dune_version
;;

let requires_link_for_lib ~scope ~allow_overlaps lib =
  let compile_info = Lib.Compile.for_lib ~allow_overlaps (Scope.libs scope) lib in
  Memo.Lazy.force (Lib.Compile.requires_link compile_info ~for_)
;;

let js_targets_of_modules modules ~module_systems ~output =
  Modules.With_vlib.fold_no_vlib_with_aliases
    modules
    ~init:Path.Set.empty
    ~alias:(fun _m acc -> acc)
    ~normal:(fun m acc ->
      if Module.has m ~ml_kind:Impl
      then
        List.fold_left
          (js_outputs_of_module ~module_systems ~output m)
          ~init:acc
          ~f:(fun acc (_, target) -> Path.Set.add acc (Path.build target))
      else acc)
;;

let js_targets_of_libs ~sctx ~scope ~module_systems ~target_dir libs =
  let of_lib lib =
    let info = Lib.info lib in
    let+ _, modules = impl_only_modules_defined_in_this_lib ~sctx ~scope ~info lib in
    let output = output_of_lib ~target_dir ~info lib in
    List.concat_map modules ~f:(fun m ->
      js_outputs_of_module ~module_systems ~output m
      |> List.map ~f:(fun (_, target) -> Path.build target))
  in
  Resolve.Memo.List.concat_map libs ~f:(fun lib ->
    let* base = of_lib lib in
    match Lib.implements lib with
    | None -> Resolve.Memo.return base
    | Some vlib ->
      let open Resolve.Memo.O in
      let* vlib = vlib in
      let+ for_vlib = Resolve.Memo.lift_memo (of_lib vlib) in
      List.rev_append for_vlib base)
;;

let compute_promote_in_source ~promote_in_source ~project ~dir ~mode ~output ~src ~dst =
  match promote_in_source with
  | false -> mode
  | true ->
    (match mode with
     | Rule.Mode.Standard | Fallback | Ignore_source_files -> mode
     | Promote p ->
       let new_into_dir =
         let dir = Path.build dir in
         let src_dir = Path.parent_exn src in
         let dst_dir = Path.Build.parent_exn dst |> Path.build in
         match output with
         | Output_kind.Private_library_or_emit _ ->
           let into_dir =
             let into_dir =
               (* interpret `(into ...)` relative to the dune file, not the `target_dir` *)
               Option.value_map p.into ~default:dir ~f:(fun into ->
                 Path.relative dir into.dir)
             in
             let segment =
               Path.descendant src_dir ~of_:dir
               |> Option.value_exn
               |> Path.as_in_source_tree_exn
             in
             Path.append_source into_dir segment
           in
           Path.reach ~from:dst_dir into_dir
         | Public_library { lib_dir; output_dir; target_dir = _ } ->
           let into_dir =
             let root = Dune_project.root project in
             let into_dir = Path.Source.append_local root output_dir in
             let segment = Path.drop_prefix_exn src_dir ~prefix:lib_dir in
             Path.Source.append_local into_dir segment
           in
           let from = Path.drop_build_context_exn dst_dir |> Path.source in
           Path.reach ~from (Path.source into_dir)
       in
       let into =
         let loc = Option.value_map p.into ~default:Loc.none ~f:(fun x -> x.loc) in
         Some { Rule.Promote.Into.loc; dir = new_into_dir }
       in
       Promote { p with into })
;;

let build_js
      ~loc
      ~dir
      ~scope
      ~pkg_name
      ~promote_in_source
      ~mode
      ~module_systems
      ~output
      ~obj_dir
      ~sctx
      ~includes
      ~(compile_flags : Ocaml_flags.t)
      ~same_lib_emission_deps
      m
  =
  let project = Scope.project scope in
  let melange_cli = Melange.Cli.of_project project in
  let* compiler = Melange_binary.melc sctx ~loc:(Some loc) ~dir in
  let src = Module.source_without_pp m ~ml_kind:Impl |> Option.value_exn in
  let cmj = Obj_dir.Module.cm_file_exn obj_dir m ~kind:(Melange Cmj) in
  let obj_dir_arg = [ Command.Args.A "-I"; Path (Obj_dir.melange_dir obj_dir) ] in
  let pkg_name_args =
    match pkg_name with
    | None -> []
    | Some pkg_name -> [ melange_cli.package_name; Package.Name.to_string pkg_name ]
  in
  let command_dir = Super_context.context sctx |> Context.build_dir |> Path.build in
  js_outputs_of_module ~module_systems ~output m
  |> Memo.parallel_iter ~f:(fun (module_system, js_output) ->
    let mode =
      compute_promote_in_source
        ~promote_in_source
        ~project
        ~dir
        ~output
        ~mode
        ~src
        ~dst:js_output
    in
    let build =
      let command =
        let melange_package_args =
          let js_modules_str = Melange.Module_system.to_string module_system in
          melange_cli.module_type :: js_modules_str :: pkg_name_args
        in
        Command.run
          ~dir:command_dir
          ~forbid_action_runner:true
          compiler
          [ Command.Args.S obj_dir_arg
          ; Command.Args.as_any includes
          ; Command.Args.dyn (Ocaml_flags.get compile_flags Melange)
          ; As melange_package_args
          ; A "-o"
          ; Target js_output
          ; Dep cmj
          ]
      in
      With_targets.map_build command ~f:(fun command ->
        let open Action_builder.O in
        let* same_lib_deps = same_lib_emission_deps m in
        Action_builder.deps same_lib_deps >>> command)
    in
    add_rule sctx ~dir ~loc ~mode build)
;;

(* attach [deps] to the specified [alias] AND the (dune default) [all] alias.

   when [alias] is not supplied, {!Melange_stanzas.Emit.implicit_alias} is
   assumed. *)
let add_deps_to_aliases ?(alias = Melange_stanzas.Emit.implicit_alias) ~dir deps =
  let alias = Alias.make alias ~dir in
  let dune_default_alias = Alias.make Alias0.all ~dir in
  let attach alias = Rules.Produce.Alias.add_deps alias deps in
  Memo.parallel_iter ~f:attach [ alias; dune_default_alias ]
;;

let melange_compile_flags ~sctx ~dir (mel : Melange_stanzas.Emit.t) =
  let common = Ordered_set_lang.Unexpanded.standard in
  let specific =
    let ocaml = Mode.Dict.make_both common in
    { Lib_mode.Map.ocaml; melange = mel.compile_flags }
  in
  Dune_lang.Ocaml_flags.Spec.make ~common ~specific
  |> Ocaml_flags_db.ocaml_flags sctx ~dir
  >>| Ocaml_flags.allow_only_melange
;;

let setup_emit_cmj_rules
      ~sctx
      ~scope
      ~expander
      ~dir_contents
      (mel : Melange_stanzas.Emit.t)
  =
  let* compile_info = compile_info ~scope mel in
  let ctx = Super_context.context sctx in
  let merlin_ident = Merlin_ident.for_exe_target (Melange_stanzas.Emit.exe_target mel) in
  let dir = Dir_contents.dir dir_contents in
  let f () =
    let* source_modules, obj_dir = emit_modules_and_obj_dir ~dir_contents ~scope mel in
    let* () = Check_rules.add_obj_dir sctx ~obj_dir for_ in
    let* modules, pp =
      let+ modules, pp =
        Buildable_rules.modules_rules
          sctx
          (Melange
             { preprocess = mel.preprocess
             ; lint = mel.lint
             ; (* why is this always false? *)
               empty_module_interface_if_absent = false
             })
          expander
          ~dir
          scope
          source_modules
          ~for_
      in
      Modules.With_vlib.modules modules, pp
    in
    let requires_link = Lib.Compile.requires_link compile_info ~for_ in
    let* flags = melange_compile_flags ~sctx ~dir mel in
    let* cctx =
      let direct_requires = Lib.Compile.direct_requires compile_info ~for_ in
      let user_written_requires =
        Some (Lib.Compile.user_written_requires_no_loc compile_info ~for_)
      in
      Compilation_context.create
        for_
        ~loc:mel.loc
        ~super_context:sctx
        ~scope
        ~obj_dir
        ~modules
        ~flags
        ~requires_link
        ~requires_compile:direct_requires
        ~user_written_requires
        ~preprocessing:pp
        ~js_of_ocaml:(Js_of_ocaml.Mode.Pair.make None)
        ~opaque:Inherit_from_settings
        ~melange_package_name:None
        ~package:mel.package
    in
    let* () =
      setup_melange_sources_copy_rules
        ~sctx
        ~dir
        ~preprocess:mel.preprocess.config
        source_modules
    in
    let* () = Module_compilation.build_all cctx in
    let* () =
      Memo.when_ (Compilation_context.bin_annot cctx) (fun () ->
        Ocaml_index.cctx_rules cctx)
    in
    let+ () =
      let emit_and_libs_deps =
        let target_dir = Melange_stanzas.Emit.target_dir ~dir mel in
        let module_systems = mel.module_systems in
        let open Action_builder.O in
        let+ () =
          js_targets_of_modules
            ~output:(Private_library_or_emit target_dir)
            ~module_systems
            modules
          |> Action_builder.path_set
        and+ () =
          let* deps =
            Resolve.Memo.read
            @@
            let open Resolve.Memo.O in
            Compilation_context.requires_link cctx
            >>= js_targets_of_libs ~sctx ~scope ~module_systems ~target_dir
          in
          Action_builder.paths deps
        in
        ()
      in
      add_deps_to_aliases ?alias:mel.alias emit_and_libs_deps ~dir
    in
    ( cctx
    , Merlin.make
        cctx
        ~libname:None
        ~preprocess:(Preprocess.Per_module.without_instrumentation mel.preprocess.config)
        ~preprocessor_deps:mel.preprocess.preprocessor_deps
        ~ident:merlin_ident )
  in
  let* () = Buildable_rules.gen_select_rules sctx compile_info ~dir ~for_ in
  Buildable_rules.with_lib_deps ctx merlin_ident ~dir ~f
;;

module Runtime_deps = struct
  type targets =
    { copy : (Path.t * Path.Build.t) list
    ; deps : Path.t list
    }

  let empty = { copy = []; deps = [] }

  let eval_local ~sctx ~dir (loc, deps) =
    match deps with
    | [] -> Memo.return Path.Set.empty
    | _ :: _ ->
      let* expander = Super_context.expander sctx ~dir in
      Lib_file_deps.eval ~expander ~loc ~paths:Allow_all deps
  ;;

  let targets =
    let raise_external_dep_error src ~for_ =
      let lib_info =
        match for_ with
        | `Library lib_info -> lib_info
        | `Emit -> assert false
      in
      let loc =
        match Lib_info.melange_runtime_deps lib_info with
        | Local (loc, _) -> loc
        | External _ -> assert false
      in
      Lib_file_deps.raise_disallowed_external_path ~loc (Lib_info.name lib_info) src
    in
    fun sctx ~dir ~output ~for_ (mel : Melange_stanzas.Emit.t) ->
      let+ deps =
        match for_ with
        | `Emit -> eval_local ~sctx ~dir mel.runtime_deps
        | `Library lib_info ->
          (match Lib_info.melange_runtime_deps lib_info with
           | External paths -> Memo.return (Path.Set.of_list paths)
           | Local (loc, dep_conf) ->
             let dir = Lib_info.src_dir (Lib_info.as_local_exn lib_info) in
             eval_local ~sctx ~dir (loc, dep_conf))
      in
      match output with
      | Output_kind.Public_library { lib_dir; _ } ->
        Path.Set.fold ~init:empty deps ~f:(fun src ({ copy; deps = _ } as acc) ->
          (match Path.as_external src with
           | None -> ()
           | Some src_e ->
             (match Path.as_external lib_dir with
              | Some lib_dir_e when Path.External.is_descendant src_e ~of_:lib_dir_e -> ()
              | Some _ | None -> raise_external_dep_error src ~for_));
          let dst = Output_kind.output_path output src in
          { acc with copy = (src, dst) :: copy })
      | Private_library_or_emit _ ->
        Path.Set.fold ~init:empty deps ~f:(fun src ({ copy; deps } as acc) ->
          match Path.as_in_build_dir src with
          | None -> { acc with deps = src :: deps }
          | Some src_build ->
            let dst = Output_kind.output_path output (Path.build src_build) in
            { acc with copy = (src, dst) :: copy })
  ;;

  type copy_kind =
    | File
    | Dir of
        { src : Path.t
        ; dst : Path.Build.t
        }

  type copy_entry =
    { src : Path.t
    ; dst : Path.Build.t
    ; kind : copy_kind
    }

  type classified =
    { output : Output_kind.t
    ; copy : copy_entry list
    ; deps : Path.t list
    }

  let classify sctx ~dir ~output ~for_ mel =
    let* { copy; deps } = targets sctx ~dir ~output ~for_ mel in
    let+ copy =
      Memo.parallel_map copy ~f:(fun (src, dst) ->
        Memo.Option.bind
          (Path.as_in_build_dir src)
          ~f:Dir_status.find_directory_target_ancestor
        >>= function
        | None ->
          let+ kind =
            Memo.Option.map (Path.as_outside_build_dir src) ~f:Fs_memo.is_directory
            >>| function
            | Some (Ok true) -> Dir { src; dst }
            | Some (Ok false) | Some (Error _) | None -> File
          in
          { src; dst; kind }
        | Some directory_target_ancestor ->
          let new_src = Path.build directory_target_ancestor in
          let new_dst =
            let rel = Path.reach ~from:src new_src in
            Path.Build.relative dst rel
          in
          Memo.return { src; dst; kind = Dir { src = new_src; dst = new_dst } })
    in
    { output; copy; deps }
  ;;
end

let setup_runtime_assets_rules
      sctx
      ~scope
      ~dir
      ~mode
      ~promote_in_source
      (mel : Melange_stanzas.Emit.t)
      { Runtime_deps.output; copy; deps }
  =
  let loc = mel.loc in
  let project = Scope.project scope in
  let* copied_paths =
    Memo.parallel_map copy ~f:(fun { Runtime_deps.src; dst; kind } ->
      let mode =
        compute_promote_in_source ~promote_in_source ~project ~dir ~output ~mode ~src ~dst
      in
      let dst_path, builder =
        match kind with
        | File -> dst, Action_builder.copy ~src ~dst
        | Dir { src; dst } -> dst, Action_builder.copy_dir ~src ~dst
      in
      let+ () = add_rule sctx ~loc ~dir ~mode builder in
      Path.build dst_path)
  in
  add_deps_to_aliases
    ?alias:mel.alias
    (Action_builder.paths (copied_paths @ deps))
    ~dir:(Output_kind.target_dir output)
;;

let modules_for_js_and_obj_dir ~sctx ~dir_contents ~scope (mel : Melange_stanzas.Emit.t) =
  let* modules, obj_dir = emit_modules_and_obj_dir ~dir_contents ~scope mel in
  let+ modules =
    if has_staged_pps mel.preprocess.config
    then
      modules_with_staged_pps
        ~sctx
        ~dir:(Dir_contents.dir dir_contents)
        ~scope
        (Melange
           { preprocess = mel.preprocess
           ; lint = mel.lint
           ; empty_module_interface_if_absent = false
           })
        modules
    else modules_in_obj_dir ~sctx ~scope ~preprocess:mel.preprocess.config modules
  in
  let modules_for_js =
    Modules.fold_user_available modules ~init:[] ~f:(fun x acc ->
      if Module.has x ~ml_kind:Impl then x :: acc else acc)
  in
  modules, modules_for_js, obj_dir
;;

let should_promote_in_source scope = Melange.Cli.promotes_in_source (Scope.project scope)

let setup_entries_js
      ~sctx
      ~dir
      ~dir_contents
      ~scope
      ~requires_link
      ~lib_config
      ~compile_flags
      ~promote_in_source
      ~target_dir
      ~mode
      (mel : Melange_stanzas.Emit.t)
  =
  let* local_modules, modules_for_js, local_obj_dir =
    modules_for_js_and_obj_dir ~sctx ~dir_contents ~scope mel
  in
  let pkg_name = Option.map mel.package ~f:Package.name in
  let loc = mel.loc in
  let module_systems = mel.module_systems in
  let includes =
    let requires_link = Resolve.return requires_link in
    cmj_includes ~requires_link ~scope lib_config
  in
  let output = Output_kind.Private_library_or_emit target_dir in
  let obj_dir = Obj_dir.of_local local_obj_dir in
  let same_lib_emission_deps =
    let modules = Modules.With_vlib.modules local_modules in
    make_same_lib_emission_deps ~sctx ~compile_flags ~modules ~obj_dir:local_obj_dir
  in
  Memo.parallel_iter modules_for_js ~f:(fun m ->
    build_js
      ~loc
      ~dir
      ~scope
      ~pkg_name
      ~promote_in_source
      ~mode
      ~module_systems
      ~output
      ~obj_dir
      ~sctx
      ~includes
      ~compile_flags
      ~same_lib_emission_deps
      m)
;;

let setup_js_rules_libraries =
  let parallel_build_source_modules ~compile_flags ~sctx ~scope ~f:build_js lib =
    let info = Lib.info lib in
    let* same_lib_emission_deps, source_modules =
      let+ lib_modules, source_modules =
        impl_only_modules_defined_in_this_lib ~sctx ~scope ~info lib
      in
      let same_lib_emission_deps =
        match Lib.Local.of_lib lib with
        | None ->
          (* Installed libraries may have private helper modules that are not
             exposed through their installed module metadata. Conservatively
             depend on all Melange object dirs so sandboxed emission can still
             resolve same-library private modules and future cross-module
             optimization has the interface metadata it needs. *)
          make_external_lib_emission_deps ~obj_dir:(Lib_info.obj_dir info)
        | Some lib ->
          make_same_lib_emission_deps
            ~sctx
            ~compile_flags
            ~modules:lib_modules
            ~obj_dir:(Lib.Local.obj_dir lib)
      in
      same_lib_emission_deps, source_modules
    in
    Memo.parallel_iter source_modules ~f:(build_js ~same_lib_emission_deps)
  in
  fun ~dir
    ~scope
    ~target_dir
    ~sctx
    ~requires_link
    ~lib_config
    ~compile_flags
    ~promote_in_source
    ~mode
    (mel : Melange_stanzas.Emit.t) ->
    let build_js = build_js ~sctx ~scope ~mode ~module_systems:mel.module_systems in
    let with_vlib_implementations =
      let vlib_implementations =
        (* vlib_name => concrete_impl *)
        List.fold_left requires_link ~init:Lib_name.Map.empty ~f:(fun acc dep ->
          match Lib_info.implements (Lib.info dep) with
          | None -> acc
          | Some (_, vlib_name) -> Lib_name.Map.add_exn acc vlib_name dep)
      in
      fun lib deps ->
        (* Depend on the concrete implementations of virtual libraries so
           that Melange can find their `.cmj` files. *)
        List.fold_left deps ~init:deps ~f:(fun acc dep ->
          match Lib_name.Map.find vlib_implementations (Lib.name dep) with
          | None -> acc
          | Some sub -> if Lib.equal sub lib then acc else sub :: acc)
    in
    Memo.parallel_iter requires_link ~f:(fun lib ->
      let info = Lib.info lib in
      let build_js =
        let loc = Lib_info.loc info in
        let obj_dir = Lib_info.obj_dir info in
        let pkg_name = Lib_info.package info in
        build_js ~loc ~promote_in_source ~pkg_name ~obj_dir
      in
      let output = output_of_lib ~target_dir ~info lib in
      let* includes =
        let+ requires_link =
          requires_link_for_lib
            ~scope
            ~allow_overlaps:mel.allow_overlapping_dependencies
            lib
          |> Resolve.Memo.map ~f:(with_vlib_implementations lib)
        in
        cmj_includes ~requires_link ~scope lib_config
      in
      let+ () =
        match Lib.implements lib with
        | None -> Memo.return ()
        | Some vlib ->
          let* vlib = Resolve.Memo.read_memo vlib in
          let vlib_info = Lib.info vlib in
          let vlib_output = output_of_lib ~target_dir ~info:vlib_info vlib in
          (match vlib_output, output with
           | Public_library _, Private_library_or_emit _ ->
             User_error.raise
               ~loc:(Lib_info.loc info)
               [ Pp.text
                   "Dune doesn't currently support building private implementations of \
                    virtual public libaries for `(modes melange)`"
               ]
               ~hints:
                 [ Pp.textf
                     "Add a `public_name` to the library `%s'."
                     (Lib_name.to_string (Lib_info.name info))
                 ]
           | Public_library _, Public_library _ | Private_library_or_emit _, _ ->
             let* includes =
               let+ requires_link =
                 let+ requires_link =
                   requires_link_for_lib
                     ~scope
                     ~allow_overlaps:mel.allow_overlapping_dependencies
                     vlib
                 in
                 let open Resolve.O in
                 let+ requires_link = requires_link in
                 (* Whenever a `concrete_lib` implementation contains a field
                    `(implements virt_lib)`, we also set up the JS targets for the
                    modules defined in `virt_lib`.

                    In the cases where `virt_lib` (concrete) modules depend on any
                    virtual modules (i.e. programming against the interface), we
                    need to make sure that the JS rules that dune emits for
                    `virt_lib` depend on `concrete_lib`, such that Melange can find
                    the correct `.cmj` file, which is needed to emit the correct
                    path in `import` / `require`. *)
                 lib :: requires_link
               in
               cmj_includes ~requires_link ~scope lib_config
             in
             parallel_build_source_modules
               ~compile_flags
               ~sctx
               ~scope
               vlib
               ~f:(build_js ~dir ~output:vlib_output ~includes ~compile_flags))
      and+ () =
        parallel_build_source_modules
          ~compile_flags
          ~sctx
          ~scope
          lib
          ~f:(build_js ~dir ~output ~includes ~compile_flags)
      in
      ())
;;

let setup_js_rules_libraries_and_entries
      ~dir_contents
      ~dir
      ~scope
      ~sctx
      ~requires_link
      ~runtime_assets
      ~promote_in_source
      ~mode
      ~target_dir
      mel
  =
  let* lib_config =
    let+ ocaml = Super_context.context sctx |> Context.ocaml in
    ocaml.lib_config
  and* compile_flags = melange_compile_flags ~sctx ~dir mel in
  let+ () =
    Memo.parallel_iter
      runtime_assets
      ~f:(setup_runtime_assets_rules sctx ~scope ~dir ~mode ~promote_in_source mel)
  and+ () =
    setup_js_rules_libraries
      ~dir
      ~scope
      ~target_dir
      ~sctx
      ~requires_link
      ~lib_config
      ~compile_flags
      ~promote_in_source
      ~mode
      mel
  and+ () =
    setup_entries_js
      ~sctx
      ~dir
      ~dir_contents
      ~scope
      ~requires_link
      ~lib_config
      ~compile_flags
      ~promote_in_source
      ~target_dir
      ~mode
      mel
  in
  ()
;;

let setup_emit_js_rules
      ~dir_contents
      ~scope
      ~sctx
      ~requires_link_resolve
      ~runtime_assets
      mel
  =
  let dir = Dir_contents.dir dir_contents in
  let target_dir = Melange_stanzas.Emit.target_dir ~dir mel in
  let promote_in_source = should_promote_in_source scope in
  let* mode =
    let* expander = Super_context.expander sctx ~dir in
    let mode =
      match mel.promote with
      | None -> Rule_mode.Standard
      | Some p -> Promote p
    in
    match promote_in_source with
    | true -> Rule_mode_expand.expand_path ~expander ~dir mode
    | false -> Rule_mode_expand.expand_str ~expander mode
  in
  match Resolve.to_result requires_link_resolve with
  | Ok requires_link ->
    setup_js_rules_libraries_and_entries
      ~dir_contents
      ~dir
      ~scope
      ~sctx
      ~requires_link
      ~runtime_assets
      ~promote_in_source
      ~mode
      ~target_dir
      mel
  | Error resolve_error ->
    (* NOTE: in multi-package projects where [melange.emit] stanzas are
       present, we can't eagerly resolve the link-time closure for
       [melange.emit] stanzas since their targets aren't public (i.e. part of a
       package). When resolution fails, we replace the JS entries with the
       resolution error inside [Action_builder.fail] to give Dune a chance to
       fail if any of the targets end up attached to a package installation. *)
    let* _, modules_for_js, _obj_dir =
      modules_for_js_and_obj_dir ~sctx ~dir_contents ~scope mel
    in
    let module_systems = mel.module_systems in
    let output = Output_kind.Private_library_or_emit target_dir in
    let loc = mel.loc in
    Memo.parallel_iter modules_for_js ~f:(fun m ->
      js_outputs_of_module ~module_systems ~output m
      |> Memo.parallel_iter ~f:(fun (_module_system, js_output) ->
        let file_targets = [ js_output ] in
        add_rule
          sctx
          ~dir
          ~loc
          ~mode
          (Action_builder.fail
             { fail = (fun () -> Resolve.raise_error_with_stack_trace resolve_error) }
           |> Action_builder.with_file_targets ~file_targets)))
;;

(* The emit stanza of melange outputs in a single output directory (and its
   descendants). We attach all .js generating rules to this root directory.

   Since we allow user defined rules in this output directory, we need to know
   when we're under the emit directory so that we load both the user defined
   rules and the rules originating from the emit stanza. *)
type t =
  { (* the directory in which the emit stanza is defined. *)
    stanza_dir : Path.Build.t
  ; (* the emit stanza itself. *)
    stanza : Melange_stanzas.Emit.t
  }

let emit_rules sctx { stanza_dir; stanza = mel } =
  let* sctx = sctx in
  let* scope = Scope.DB.find_by_dir stanza_dir in
  let target_dir = Melange_stanzas.Emit.target_dir ~dir:stanza_dir mel in
  let* compile_info = compile_info ~scope mel in
  let* requires_link_resolve =
    Lib.Compile.requires_link compile_info ~for_ |> Memo.Lazy.force
  in
  let+ runtime_assets =
    match Resolve.to_result requires_link_resolve with
    | Error _ -> Memo.return []
    | Ok requires_link ->
      let+ emit_assets =
        let output = Output_kind.Private_library_or_emit target_dir in
        Runtime_deps.classify sctx ~dir:stanza_dir ~output ~for_:`Emit mel
      and+ lib_assets =
        Memo.parallel_map requires_link ~f:(fun lib ->
          let info = Lib.info lib in
          let output = output_of_lib ~target_dir ~info lib in
          Runtime_deps.classify sctx ~dir:stanza_dir ~output ~for_:(`Library info) mel)
      in
      emit_assets :: lib_assets
  in
  let directory_targets =
    List.fold_left
      runtime_assets
      ~init:Path.Build.Map.empty
      ~f:(fun acc { Runtime_deps.copy; _ } ->
        List.fold_left copy ~init:acc ~f:(fun acc { Runtime_deps.kind; _ } ->
          match kind with
          | File -> acc
          | Dir { dst; _ } -> Path.Build.Map.set acc dst mel.loc))
  in
  let rules =
    Rules.collect_unit (fun () ->
      let* dir_contents = Dir_contents.get sctx ~dir:stanza_dir in
      setup_emit_js_rules
        ~dir_contents
        ~scope
        ~sctx
        ~requires_link_resolve
        ~runtime_assets
        mel)
  in
  directory_targets, rules
;;

(* Detect if [dir] is under the target directory of a melange.emit stanza. *)
let under_melange_emit_target =
  let memo =
    Memo.create_rec
      "under-melange-emit-target"
      ~input:(module Path.Build)
      (fun under_melange_emit_target dir ->
         match Path.Build.parent dir with
         | None -> Memo.return None
         | Some parent ->
           Dune_load.stanzas_in_dir parent
           >>= (function
            | None -> under_melange_emit_target parent
            | Some stanzas ->
              Dune_file.find_stanzas stanzas Melange_stanzas.Emit.key
              >>= Memo.List.find_map ~f:(fun (mel : Melange_stanzas.Emit.t) ->
                let target_dir = Melange_stanzas.Emit.target_dir ~dir:parent mel in
                match Path.Build.equal target_dir dir with
                | false -> Memo.return None
                | true ->
                  (* Several stanzas may share the target when enabled in
                     different contexts. Pick the enabled one. *)
                  let+ enabled =
                    let* expander =
                      let* sctx =
                        Context.DB.by_dir dir >>| Context.name >>= Super_context.find_exn
                      in
                      Super_context.expander sctx ~dir
                    in
                    Expander.eval_blang expander mel.enabled_if
                  in
                  Option.some_if enabled mel)
              >>= (function
               | None -> under_melange_emit_target parent
               | Some stanza -> Memo.return @@ Some { stanza_dir = parent; stanza })))
  in
  fun ~dir -> Memo.exec memo dir
;;

let gen_emit_rules sctx ~dir ({ stanza_dir; stanza } as for_melange) =
  match Path.Build.equal dir (Melange_stanzas.Emit.target_dir ~dir:stanza_dir stanza) with
  | false -> Memo.return None
  | true ->
    under_melange_emit_target ~dir:stanza_dir
    >>| (function
     | None -> Some (emit_rules sctx for_melange)
     | Some { stanza_dir = _; stanza = parent_stanza } ->
       let main_message = Pp.text "melange.emit stanzas cannot be nested" in
       let compound =
         let main = User_message.make ~loc:stanza.loc [ main_message ] in
         let related =
           [ User_message.make
               ~loc:parent_stanza.loc
               [ Pp.text "under this melange stanza" ]
           ]
         in
         [ Compound_user_error.make ~main ~related ]
       in
       User_error.raise
         ~loc:stanza.loc
         ~compound
         [ main_message
         ; Pp.enumerate ~f:Loc.pp_file_colon_line [ parent_stanza.loc; stanza.loc ]
         ]
         ~hints:[ Pp.text "Move both `melange.emit' stanzas to the same level." ])
;;

module Gen_rules = Build_config.Gen_rules

let setup_emit_js_rules sctx ~dir =
  under_melange_emit_target ~dir
  >>= function
  | Some melange ->
    gen_emit_rules sctx ~dir melange
    >>= (function
     | None -> Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
     | Some melange ->
       let+ directory_targets, rules = melange in
       Gen_rules.make ~directory_targets rules)
  | None ->
    (* this should probably be handled by [Dir_status] *)
    Dune_load.stanzas_in_dir dir
    >>= (function
     | None -> Memo.return Gen_rules.no_rules
     | Some dune_file ->
       let+ build_dir_only_sub_dirs =
         Dune_file.find_stanzas dune_file Melange_stanzas.Emit.key
         >>| Filename.Set.of_list_map ~f:(fun (mel : Melange_stanzas.Emit.t) ->
           Filename.of_string_exn mel.target)
         >>| Subdir_set.of_set
         >>| Gen_rules.Build_only_sub_dirs.singleton ~dir
       in
       Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty))
;;
