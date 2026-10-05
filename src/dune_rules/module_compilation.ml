open Import
open Memo.O

(* Arguments for the compiler to prevent it from being too clever.

   The compiler creates the cmi when it thinks a .ml file has no corresponding
   .mli. However this behavior is a bit racy and doesn't work well when the
   extension is not .ml or when the .ml and .mli are in different directories.
   This flags makes the compiler think there is a .mli file and will the read
   the cmi file rather than create it. *)
let force_read_cmi ~obj_dir ~version ~src ~cm_kind module_ : _ Command.Args.t =
  let cmi_file =
    Obj_dir.Module.cm_file_exn obj_dir module_ ~kind:(Lib_mode.Cm_kind.cmi cm_kind)
    |> Path.build
  in
  match Version.supports_cmi_file version, Lib_mode.of_cm_kind cm_kind with
  | true, Ocaml _ -> S [ A "-cmi-file"; Dep cmi_file ]
  | _ ->
    S
      [ As [ "-intf-suffix"; Filename.Extension.Or_empty.to_string (Path.extension src) ]
      ; Hidden_deps (Dep.Set.of_files [ cmi_file ])
      ]
;;

(* Build the cm* if the corresponding source is present, in the case of cmi if
   the mli is not present it is added as additional target to the .cmo
   generation *)

let opens modules m =
  Command.Args.As (Modules.With_vlib.local_open modules m |> Ocaml_flags.open_flags)
;;

let as_parameter_arg m =
  Command.Args.As (if Module.kind m = Parameter then [ "-as-parameter" ] else [])
;;

let as_argument_for cctx m =
  Command.Args.dyn
    (let open Action_builder.O in
     let impl = Compilation_context.implements cctx in
     Virtual_rules.implements_parameter impl m
     |> Resolve.Memo.read
     >>| function
     | None -> []
     | Some parameter -> [ "-as-argument-for"; Module_name.to_string parameter ])
;;

let parameters cctx =
  Command.Args.dyn
    (let open Action_builder.O in
     Resolve.Memo.read (Compilation_context.parameters cctx)
     >>| List.concat_map ~f:(fun m -> [ "-parameter"; Module_name.to_string m ]))
;;

let add_rule ?mode ?loc ~can_go_in_shared_cache sctx ~dir build =
  let build =
    if can_go_in_shared_cache
    then
      Action_builder.With_targets.map
        build
        ~f:(Action.Full.add_can_go_in_shared_cache true)
    else build
  in
  Super_context.add_rule sctx ?mode ?loc ~dir build
;;

let other_cm_files
      ~opaque
      ~cm_kind
      ~obj_dir
      ~cms_cmt_dependency
      ~bin_annot
      ~bin_annot_cms
      ~is_ox
  =
  List.concat_map ~f:(fun m ->
    let cmi_kind = Lib_mode.Cm_kind.cmi cm_kind in
    let deps = [ Path.build (Obj_dir.Module.cm_file_exn obj_dir m ~kind:cmi_kind) ] in
    let deps =
      if Module.has m ~ml_kind:Impl && cm_kind = Ocaml Cmx && not opaque
      then (
        let cmx = Obj_dir.Module.cm_file_exn obj_dir m ~kind:(Ocaml Cmx) in
        Path.build cmx :: deps)
      else if Module.has m ~ml_kind:Impl && cm_kind = Melange Cmj
      then (
        let cmj = Obj_dir.Module.cm_file_exn obj_dir m ~kind:(Melange Cmj) in
        Path.build cmj :: deps)
      else deps
    in
    (* Add .cms/.cmt dependencies when enabled. Like .cmx dependencies, these are
       skipped when -opaque is used. *)
    let cms_cmt_deps =
      let open Workspace.Context.Cms_cmt_dependency in
      match cms_cmt_dependency with
      | No_dependency -> []
      | Depends_on_cms when bin_annot_cms && is_ox && not opaque ->
        (* We pass as [cm_kind] [Ocaml Cmx/Cmi] but the specific [cm_kind]
           doesn't matter here: .cms/.cmt files are stored in byte_dir
           regardless (see [Obj_dir.Module.cms_file]). *)
        List.filter_opt
          [ Obj_dir.Module.cms_file obj_dir m ~ml_kind:Impl ~cm_kind:(Ocaml Cmx)
          ; Obj_dir.Module.cms_file obj_dir m ~ml_kind:Intf ~cm_kind:(Ocaml Cmi)
          ]
        |> List.map ~f:Path.build
      | Depends_on_cms -> []
      | Depends_on_cmt when bin_annot && is_ox && not opaque ->
        List.filter_opt
          [ Obj_dir.Module.cmt_file obj_dir m ~ml_kind:Impl ~cm_kind:(Ocaml Cmx)
          ; Obj_dir.Module.cmt_file obj_dir m ~ml_kind:Intf ~cm_kind:(Ocaml Cmi)
          ]
        |> List.map ~f:Path.build
      | Depends_on_cmt -> []
    in
    cms_cmt_deps @ deps)
;;

let cm_kind_can_go_in_shared_cache = function
  | Lib_mode.Cm_kind.Melange _ -> true
  | Lib_mode.Cm_kind.Ocaml _ -> false
;;

let copy_interface ~sctx ~dir ~obj_dir ~cm_kind m =
  (* symlink the .cmi into the public interface directory *)
  Memo.when_
    (Module.visibility m <> Visibility.Private
     && Obj_dir.need_dedicated_public_dir obj_dir)
    (fun () ->
       let can_go_in_shared_cache = cm_kind_can_go_in_shared_cache cm_kind in
       let cmi_kind = Lib_mode.Cm_kind.cmi cm_kind in
       add_rule
         ~can_go_in_shared_cache
         sctx
         ~dir
         (Action_builder.symlink
            ~src:(Path.build (Obj_dir.Module.cm_file_exn obj_dir m ~kind:cmi_kind))
            ~dst:(Obj_dir.Module.cm_public_file_exn obj_dir m ~kind:cmi_kind)))
;;

let melange_js_basename m =
  match Module.file ~ml_kind:Impl m with
  | Some s ->
    (* we aren't using Filename.extension because we want to handle
       filenames such as foo.pp.ml *)
    (match String.lsplit2 (Path.basename s |> Filename.to_string) ~on:'.' with
     | None ->
       Code_error.raise
         "could not extract module name from file path"
         [ "module", Module.to_dyn m ]
     | Some (module_name, _) -> Filename.of_string_exn module_name)
  | None ->
    Code_error.raise
      "could not find melange source from module"
      [ "module", Module.to_dyn m ]
;;

let melange_args (cctx : Compilation_context.t) (cm_kind : Lib_mode.Cm_kind.t) module_ =
  match cm_kind with
  | Ocaml (Cmi | Cmo | Cmx) | Melange Cmi -> []
  | Melange Cmj ->
    let melange_cli =
      let scope = Compilation_context.scope cctx in
      let dune_project = Scope.project scope in
      Melange.Cli.of_project dune_project
    in
    let mel_package_name, mel_package_output =
      let package_output =
        Module.source ~ml_kind:Impl module_
        |> Option.value_exn
        |> Module.File.original_path
        |> Path.parent_exn
      in
      match Compilation_context.melange_package_name cctx with
      | None -> [], package_output
      | Some lib_name ->
        let dir =
          let package_output = Path.as_in_build_dir_exn package_output in
          let lib_root_dir = Path.build (Compilation_context.dir cctx) in
          let src_dir = Path.build package_output in
          let build_dir = Compilation_context.context cctx |> Context.build_dir in
          Path.drop_prefix_exn src_dir ~prefix:lib_root_dir
          |> Path.Local.to_string
          |> Path.Build.relative build_dir
        in
        ( [ Command.Args.A melange_cli.package_name; A (Lib_name.to_string lib_name) ]
        , Path.build dir )
    in
    Command.Args.A melange_cli.stop_after_cmj
    :: A melange_cli.package_output
    :: Command.Args.Path mel_package_output
    :: A melange_cli.module_name
    :: A (melange_js_basename module_ |> Filename.to_string)
    :: mel_package_name
;;

module Cm_files = struct
  type t =
    { src : Path.t
    ; dst : Path.Build.t
    ; obj : Path.Build.t option
    ; cmt : Path.Build.t option
    ; cms : Path.Build.t option
    }

  let make cctx m ~cm_kind =
    let ml_kind = Lib_mode.Cm_kind.source cm_kind in
    Option.map (Module.file m ~ml_kind) ~f:(fun src ->
      let obj_dir = Compilation_context.obj_dir cctx in
      let ocaml = Compilation_context.ocaml cctx in
      let dst = Obj_dir.Module.cm_file_exn obj_dir m ~kind:cm_kind in
      let obj =
        match cm_kind with
        | Ocaml Cmx -> Obj_dir.Module.o_file obj_dir m ~ext_obj:ocaml.lib_config.ext_obj
        | Ocaml (Cmi | Cmo) | Melange _ -> None
      in
      let cmt =
        match cm_kind with
        | Ocaml Cmx -> None
        | Ocaml (Cmi | Cmo) | Melange _ ->
          if Compilation_context.bin_annot cctx
          then Obj_dir.Module.cmt_file obj_dir m ~cm_kind ~ml_kind
          else None
      in
      let cms =
        match cm_kind with
        | Ocaml Cmx | Melange _ -> None
        | Ocaml (Cmi | Cmo) ->
          if Compilation_context.bin_annot_cms cctx && Ocaml_config.ox ocaml.ocaml_config
          then Obj_dir.Module.cms_file obj_dir m ~cm_kind ~ml_kind
          else None
      in
      { src; dst; obj; cmt; cms })
  ;;

  let targets { src = _; dst; obj; cmt; cms } =
    dst :: List.filter_opt [ obj; cmt; cms ] |> Path.Build.Set.of_list
  ;;
end

let writes_interface ~cm_kind m =
  match cm_kind with
  | Lib_mode.Cm_kind.Ocaml Cmi | Melange Cmi -> true
  | Ocaml Cmo | Melange Cmj ->
    (not (Module.has m ~ml_kind:Intf)) && Module.kind m <> Impl_vmodule
  | Ocaml Cmx -> false
;;

let cm_targets ~obj_dir ~cm_kind ~write_cmi m files =
  let targets = Cm_files.targets files in
  match cm_kind with
  | (Lib_mode.Cm_kind.Ocaml Cmo | Melange Cmj) when write_cmi ->
    Path.Build.Set.add
      targets
      (Obj_dir.Module.cm_file_exn obj_dir m ~kind:(Lib_mode.Cm_kind.cmi cm_kind))
  | Ocaml (Cmi | Cmo | Cmx) | Melange (Cmi | Cmj) -> targets
;;

let cm_action
      cctx
      ~force_write_cmi
      ~precompiled_cmi
      ~cm_kind
      ~compiler
      ~rule_dir
      { Cm_files.src; dst; obj = _; cmt; cms }
      m
  =
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  let obj_dir = Compilation_context.obj_dir cctx in
  let ctx = Super_context.context sctx in
  let mode = Lib_mode.of_cm_kind cm_kind in
  let ocaml = Compilation_context.ocaml cctx in
  let sandbox =
    match Module.kind m with
    | Root ->
      (* Prevent local modules from shadowing modules referenced by the root. *)
      Sandbox_config.needs_sandboxing
    | _ -> Compilation_context.sandbox cctx
  in
  let ml_kind = Lib_mode.Cm_kind.source cm_kind in
  let original = Module.source_without_pp m ~ml_kind in
  let extra_args : _ Command.Args.t =
    if precompiled_cmi
    then
      (* CR-someday Alizter: We should use the correct precompiled cmi here.
         Currently, we don't have easy access to it. *)
      As [ "-intf-suffix"; Filename.Extension.Or_empty.to_string (Path.extension src) ]
    else (
      match cm_kind with
      (* Without an mli, ocamlc owns the cmi; native compilation reads it. *)
      | (Ocaml Cmo | Melange Cmj)
        when (not (Module.has m ~ml_kind:Intf)) && Module.kind m <> Impl_vmodule ->
        if force_write_cmi
        then As [ "-intf-suffix"; ".dummy-ignore-mli" ]
        else Command.Args.empty
      | Ocaml (Cmo | Cmx) | Melange Cmj ->
        force_read_cmi ~obj_dir ~version:ocaml.version ~cm_kind ~src m
      | Ocaml Cmi | Melange Cmi -> Command.Args.empty)
  in
  let opaque = Compilation_context.opaque cctx in
  let other_cm_files =
    let dep_graph = Ml_kind.Dict.get (Compilation_context.dep_graphs cctx) ml_kind in
    let module_deps = Dep_graph.deps_of dep_graph m in
    let cms_cmt_dependency = Compilation_context.cms_cmt_dependency cctx in
    let bin_annot = Compilation_context.bin_annot cctx in
    let bin_annot_cms = Compilation_context.bin_annot_cms cctx in
    let is_ox = Ocaml_config.ox ocaml.ocaml_config in
    Action_builder.dyn_paths_unit
      (Action_builder.map
         module_deps
         ~f:
           (other_cm_files
              ~opaque
              ~cm_kind
              ~obj_dir
              ~cms_cmt_dependency
              ~bin_annot
              ~bin_annot_cms
              ~is_ox))
  in
  let cmt_args =
    match cmt with
    | None -> Command.Args.empty
    | Some _ ->
      let annots =
        [ "-bin-annot" ]
        @
        if Version.supports_bin_annot_occurrences ocaml.version
        then [ "-bin-annot-occurrences" ]
        else []
      in
      Command.Args.As annots
  in
  let cms_args =
    match cms with
    | None -> Command.Args.empty
    | Some _ -> Command.Args.As [ "-bin-annot-cms" ]
  in
  let opaque_arg : _ Command.Args.t =
    let intf_only = cm_kind = Ocaml Cmi && not (Module.has m ~ml_kind:Impl) in
    if opaque || (intf_only && Ocaml.Version.supports_opaque_for_mli ocaml.version)
    then A "-opaque"
    else Command.Args.empty
  in
  let flags =
    let flags = Ocaml_flags.get (Compilation_context.flags cctx) mode in
    match cm_kind with
    | Ocaml _ -> Command.Args.dyn flags
    | Melange cm_kind ->
      (let open Action_builder.O in
       let* flags = flags in
       let+ stdlib_deps =
         if List.mem flags "-nostdlib" ~equal:String.equal
         then Action_builder.return Dep.Set.empty
         else
           Melange_binary.stdlib_deps
             sctx
             ~loc:(Compilation_context.loc cctx)
             ~dir
             ~cm_kind
           |> Action_builder.of_memo
       in
       flags, stdlib_deps)
      |> Action_builder.dyn_deps
      |> Command.Args.dyn
  in
  let pp_flags, sandbox =
    match Module.pp_flags m with
    | None -> Command.Args.empty, sandbox
    | Some (pp, sandbox') -> Command.Args.dyn pp, Sandbox_config.inter sandbox sandbox'
  in
  let opens =
    let modules = Compilation_context.modules cctx in
    opens modules m
  in
  let obj_dirs =
    Obj_dir.all_obj_dirs obj_dir ~mode
    |> List.concat_map ~f:(fun p -> [ Command.Args.A "-I"; Path (Path.build p) ])
  in
  let open Action_builder.O in
  other_cm_files
  >>> Command.run'
        ~dir:(Path.build (Context.build_dir ctx))
        ~sandbox
        ~env:
          (match mode with
           | Melange -> Ocaml_runtime_env.melange sctx ~dir
           | Ocaml _ -> Ocaml_runtime_env.toolchain sctx ~dir:rule_dir Env.empty)
        ~forbid_action_runner:true
        compiler
        [ flags
        ; pp_flags
        ; cmt_args
        ; cms_args
        ; Command.Args.S obj_dirs
        ; Lib_mode.Cm_kind.Map.get (Compilation_context.includes cctx) cm_kind
        ; extra_args
        ; as_parameter_arg m
        ; as_argument_for cctx m
        ; parameters cctx
        ; S (melange_args cctx cm_kind m)
        ; A "-no-alias-deps"
        ; opaque_arg
        ; opens
        ; A "-o"
        ; Path (Path.build dst)
        ; A "-c"
        ; Command.Ml_kind.flag ml_kind
        ; Dep src
        ; (* We add a hidden dependency on the original, pre-PPX source
             file, which the compiler wants to find to display error
             location snippets. *)
          Hidden_deps (Dep.Set.of_files (Option.to_list original))
        ]
;;

let build_cm cctx ~force_write_cmi ~precompiled_cmi ~defer_action ~cm_kind (m : Module.t) =
  if force_write_cmi && precompiled_cmi
  then Code_error.raise "force_write_cmi and precompiled_cmi are mutually exclusive" [];
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  let obj_dir = Compilation_context.obj_dir cctx in
  let ocaml = Compilation_context.ocaml cctx in
  let* compiler =
    match Lib_mode.of_cm_kind cm_kind with
    | Melange ->
      let loc = Compilation_context.loc cctx in
      let+ melc = Melange_binary.melc sctx ~loc ~dir in
      Some melc
    | Ocaml mode ->
      Memo.return
        (match Ocaml_toolchain.compiler ocaml mode with
         | Ok _ as compiler -> Some compiler
         | Error _ -> None)
  in
  match compiler with
  | None -> Memo.return ()
  | Some compiler ->
    (match Cm_files.make cctx m ~cm_kind with
     | None -> Memo.return ()
     | Some files ->
       let write_cmi =
         writes_interface ~cm_kind m
         && (not precompiled_cmi)
         && ((not force_write_cmi) || Lib_mode.Cm_kind.source cm_kind = Intf)
       in
       let* () =
         Memo.when_ write_cmi (fun () -> copy_interface ~dir ~obj_dir ~sctx ~cm_kind m)
       in
       let rule_dir =
         let dune_version =
           Compilation_context.scope cctx |> Scope.project |> Dune_project.dune_version
         in
         (* TODO DUNE4 get rid of the old behavior *)
         if dune_version >= (3, 7)
         then dir
         else Context.build_dir (Super_context.context sctx)
       in
       let build =
         if defer_action
         then
           let open Action_builder.O in
           let* () = Action_builder.return () in
           cm_action
             cctx
             ~force_write_cmi
             ~precompiled_cmi
             ~cm_kind
             ~compiler
             ~rule_dir
             files
             m
         else
           cm_action
             cctx
             ~force_write_cmi
             ~precompiled_cmi
             ~cm_kind
             ~compiler
             ~rule_dir
             files
             m
       in
       let targets = cm_targets ~obj_dir ~cm_kind ~write_cmi m files in
       let action_with_targets =
         Action_builder.with_targets build ~targets:(Targets.Files.create targets)
       in
       let can_go_in_shared_cache = cm_kind_can_go_in_shared_cache cm_kind in
       add_rule
         ~can_go_in_shared_cache
         sctx
         ~dir:rule_dir
         ?loc:(Compilation_context.loc cctx)
         action_with_targets)
;;

let build_module_rules
      ?(force_write_cmi = false)
      ?(precompiled_cmi = false)
      ~defer_action
      cctx
      m
  =
  let open Memo.O in
  let build_cm = build_cm cctx m ~force_write_cmi ~precompiled_cmi ~defer_action in
  match Compilation_context.for_ cctx with
  | Ocaml ->
    let* () = build_cm ~cm_kind:(Ocaml Cmo)
    and* () = build_cm ~cm_kind:(Ocaml Cmx)
    and* () =
      Memo.when_ (not precompiled_cmi) (fun () -> build_cm ~cm_kind:(Ocaml Cmi))
    in
    let obj_dir = Compilation_context.obj_dir cctx in
    (match Obj_dir.Module.cm_file obj_dir m ~kind:(Ocaml Cmo) with
     | None -> Memo.return ()
     | Some src ->
       let ml_kind = Ml_kind.Impl in
       let dep_graph = Ml_kind.Dict.get (Compilation_context.dep_graphs cctx) ml_kind in
       let module_deps = Dep_graph.deps_of dep_graph m in
       Memo.parallel_iter Js_of_ocaml.Mode.all ~f:(fun mode ->
         Compilation_context.js_of_ocaml cctx
         |> Js_of_ocaml.Mode.Pair.select ~mode
         |> Memo.Option.iter ~f:(fun in_context ->
           (* Build *.cmo.js / *.wasmo *)
           let sctx = Compilation_context.super_context cctx in
           let dir = Compilation_context.dir cctx in
           let action () =
             Jsoo_rules.build_cm
               cctx
               ~dir
               ~in_context
               ~mode
               ~src:(Path.build src)
               ~obj_dir
               ~deps:module_deps
               ~config:None
           in
           let action_with_targets =
             let target =
               Jsoo_rules.cm_target ~mode ~src:(Path.build src) ~obj_dir ~config:None
             in
             let build =
               let open Action_builder.O in
               let* { With_targets.build; targets } = Action_builder.delayed action in
               let expected = Targets.Validated.file target in
               match Targets.validate targets with
               | Valid actual
                 when Path.Build.equal actual.root expected.root
                      && Filename.Set.equal actual.files expected.files
                      && Filename.Set.is_empty actual.dirs -> build
               | _ ->
                 Code_error.raise
                   "Deferred compilation targets differ from their declaration"
                   [ "target", Path.Build.to_dyn target
                   ; "actual", Targets.to_dyn targets
                   ]
             in
             Action_builder.with_targets build ~targets:(Targets.File.create target)
           in
           Super_context.add_rule sctx ~dir action_with_targets)))
  | Melange ->
    let+ () = build_cm ~cm_kind:(Melange Cmj)
    and+ () =
      Memo.when_ (not precompiled_cmi) (fun () -> build_cm ~cm_kind:(Melange Cmi))
    in
    ()
;;

let melange_all_alias cctx =
  let project = Compilation_context.scope cctx |> Scope.project in
  let dir = Compilation_context.dir cctx in
  let predicate_dir =
    let obj_dir = Compilation_context.obj_dir cctx in
    Obj_dir.melange_dir obj_dir
  in
  let predicate =
    [ Lib_mode.Cm_kind.ext (Melange Cmi); Lib_mode.Cm_kind.ext (Melange Cmj) ]
    |> Glob.matching_extensions
    |> Predicate_lang.Glob.of_glob
  in
  let deps =
    File_selector.of_predicate_lang
      ~dir:(Path.build predicate_dir)
      ~only_generated_files:(Dune_project.dune_version project >= (3, 0))
      predicate
    |> Action_builder.paths_matching_unit ~loc:Loc.none
  in
  Rules.Produce.Alias.add_deps (Alias.make Alias0.all ~dir) deps
;;

let build_module ?force_write_cmi ?precompiled_cmi cctx m =
  let* () =
    build_module_rules ?force_write_cmi ?precompiled_cmi ~defer_action:false cctx m
  in
  match Compilation_context.for_ cctx with
  | Ocaml -> Memo.return ()
  | Melange -> melange_all_alias cctx
;;

let build_module_rules cctx m =
  build_module_rules ~defer_action:(Compilation_context.for_ cctx = Ocaml) cctx m
;;

let build_inference_alias cctx ~name ~aliases =
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  let obj_dir = Compilation_context.obj_dir cctx in
  let name = Module_name.Unique.of_name_assuming_needs_no_mangling name in
  let file ext =
    Path.Build.relative_fname
      (Obj_dir.obj_dir obj_dir)
      (Module_name.Unique.artifact_filename name ~ext)
  in
  let source = file Filename.Extension.mli in
  let cmi = file (Lib_mode.Cm_kind.ext (Ocaml Cmi)) in
  let contents =
    List.map aliases ~f:(fun m ->
      let name = Module.obj_name m |> Module_name.Unique.to_name ~loc:Loc.none in
      sprintf "  include %s\n" (Module_name.to_string name))
    |> String.concat ~sep:""
  in
  let* () =
    (* The structure preserves type equalities for instantiated libraries. *)
    Action_builder.write_file
      source
      ("include module type of struct\n" ^ contents ^ "end\n")
    |> Super_context.add_rule sctx ~dir
  in
  let ocaml = Compilation_context.ocaml cctx in
  let+ () =
    Command.run
      (Ok ocaml.ocamlc)
      ~env:(Ocaml_runtime_env.toolchain sctx ~dir Env.empty)
      ~dir:(Path.build (Context.build_dir (Super_context.context sctx)))
      ~sandbox:Sandbox_config.needs_sandboxing
      ~forbid_action_runner:true
      [ Command.Args.As [ "-no-alias-deps"; "-c" ]
      ; (if Ocaml.Version.supports_opaque_for_mli ocaml.version then A "-opaque" else S [])
      ; parameters cctx
      ; A "-I"
      ; Path (Path.build (Obj_dir.byte_dir obj_dir))
      ; Command.Args.as_any
          (Lib_mode.Cm_kind.Map.get (Compilation_context.includes cctx) (Ocaml Cmi))
      ; Hidden_deps
          (Dep.Set.of_files (Obj_dir.Module.L.cm_files obj_dir aliases ~kind:(Ocaml Cmi)))
      ; A "-o"
      ; Target cmi
      ; Command.Ml_kind.flag Intf
      ; Dep (Path.build source)
      ]
    |> Super_context.add_rule sctx ~dir
  in
  cmi
;;

let ocamlc_i_action ~impl_deps ~alias cctx (m : Module.t) =
  let obj_dir = Compilation_context.obj_dir cctx in
  let sctx = Compilation_context.super_context cctx in
  let ctx = Super_context.context sctx in
  let src = Option.value_exn (Module.file m ~ml_kind:Impl) in
  let original = Module.source_without_pp m ~ml_kind:Impl in
  let sandbox =
    match Module.kind m with
    | Root -> Sandbox_config.needs_sandboxing
    | _ -> Compilation_context.sandbox cctx
  in
  let pp_flags, sandbox =
    match Module.pp_flags m with
    | None -> Command.Args.empty, sandbox
    | Some (pp_flags, pp_sandbox) ->
      Command.Args.dyn pp_flags, Sandbox_config.inter sandbox pp_sandbox
  in
  let cm_deps =
    Action_builder.dyn_paths_unit
      (let open Action_builder.O in
       impl_deps
       >>| List.concat_map ~f:(fun m ->
         [ Path.build (Obj_dir.Module.cm_file_exn obj_dir m ~kind:(Ocaml Cmi)) ]))
  in
  let ocaml_flags = Ocaml_flags.get (Compilation_context.flags cctx) (Ocaml Byte) in
  let modules = Compilation_context.modules cctx in
  let opens =
    match alias with
    | None -> opens modules m
    | Some cmi ->
      Command.Args.S
        [ opens modules m
        ; A "-no-alias-deps"
        ; A "-I"
        ; Path (Path.build (Path.Build.parent_exn cmi))
        ; Hidden_deps (Dep.Set.of_files [ Path.build cmi ])
        ]
  in
  let ocaml = Compilation_context.ocaml cctx in
  let open Action_builder.O in
  cm_deps
  >>> Command.run'
        (Ok ocaml.ocamlc)
        ~env:
          (Ocaml_runtime_env.toolchain sctx ~dir:(Compilation_context.dir cctx) Env.empty)
        ~dir:(Path.build (Context.build_dir ctx))
        ~sandbox
        ~forbid_action_runner:true
        [ Command.Args.dyn ocaml_flags
        ; pp_flags
        ; A "-I"
        ; Path (Path.build (Obj_dir.byte_dir obj_dir))
        ; Lib_mode.Cm_kind.Map.get (Compilation_context.includes cctx) (Ocaml Cmo)
        ; as_parameter_arg m
        ; as_argument_for cctx m
        ; parameters cctx
        ; opens
        ; A "-short-paths"
        ; A "-i"
        ; Command.Ml_kind.flag Impl
        ; Dep src
        ; Hidden_deps (Dep.Set.of_files (Option.to_list original))
        ; Hidden_deps
            (Dep.Set.singleton
               (Dep.file_selector
                  (File_selector.of_glob
                     ~dir:ocaml.lib_config.stdlib_dir
                     (Glob.of_string "*.cmi"))))
        ]
;;

let ocamlc_i ~impl_deps ~alias cctx m ~output =
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  ocamlc_i_action ~impl_deps ~alias cctx m
  |> Action_builder.with_stdout_to output
  |> Super_context.add_rule sctx ~dir
;;

let infer_interface cctx m =
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  let action =
    let source_file =
      match Module.source_without_pp m ~ml_kind:Intf with
      | Some source_file -> Path.as_in_build_dir_exn source_file
      | None ->
        Module.source_without_pp m ~ml_kind:Impl
        |> Option.value_exn
        |> Path.set_extension ~ext:Filename.Extension.mli
        |> Path.as_in_build_dir_exn
    in
    let source_path = Path.build source_file in
    let open Action_builder.O in
    let+ action =
      let impl_deps =
        let dep_graphs = Compilation_context.dep_graphs cctx in
        Dep_graph.deps_of (Ml_kind.Dict.get dep_graphs Impl) m
      in
      ocamlc_i_action ~impl_deps ~alias:None cctx m
    and+ () = Action_builder.paths_existing [ source_path ] in
    Action.Full.map action ~f:(fun action ->
      let correction_file =
        Path.Build.extend_basename source_file ~suffix:Filename.corrected
      in
      Action.progn
        [ Action.with_stdout_to correction_file action
        ; Action.diff ~optional:true source_path correction_file
        ])
  in
  Super_context.execute_action_stdout
    sctx
    ~loc:(Option.value (Compilation_context.loc cctx) ~default:Loc.none)
    ~dir
    action
  >>| fun (_ : string) -> ()
;;

module Alias_module = struct
  (* The alias module is an implementation detail to support wrapping library
     modules under a single toplevel name. Since OCaml doesn't have proper
     support for namespacing at the moment, in order to expose module `X` of
     library `foo` as `Foo.X`, Dune does the following:

     - it compiles x.ml to Foo__X.cmo, Foo__X.cmx, Foo__X.o, ... - it implicitly
       exposes a module alias [module X = Foo__X] to all the modules of the `foo`
       library

     The second point is achieved by implicitly opening a module containing such
     aliases for all modules of `foo` when compiling modules of `foo` via the
     `-open` option of the compiler. This module is called the alias module and
     is implicitly generated by Dune.*)

  module Literals = struct
    let header = "(* generated by dune *)\n"
    let canonical_prefix = "\n(** @canonical "
    let canonical_path_separator = '.'
    let canonical_suffix = " *)\nmodule "
    let alias_separator = " = "
    let alias_suffix = "\n"
    let shadowed_prefix = "\nmodule "
    let shadowed_definition_suffix = " = struct end\n"
    let shadowed_deprecation = "[@@deprecated \"this module is shadowed\"]\n"
  end

  module Alias = struct
    type t =
      { local_name : Module_name.t
      ; canonical_path : Module_name.Path.t
      ; obj_name : Module_name.Unique.t
      }

    let add_canonical_path builder (name :: names : Module_name.Path.t) =
      let open Literals in
      String_builder.add_string builder (Module_name.to_string name);
      List.iter names ~f:(fun name ->
        String_builder.add_char builder canonical_path_separator;
        String_builder.add_string builder (Module_name.to_string name))
    ;;

    let length =
      let static_length =
        let open Literals in
        String.length canonical_prefix
        + String.length canonical_suffix
        + String.length alias_separator
        + String.length alias_suffix
      in
      let module_name_length name =
        let name = Module_name.to_string name in
        String.length name
      in
      let canonical_path_length (name :: names : Module_name.Path.t) =
        let init = module_name_length name in
        List.fold_left names ~init ~f:(fun length name ->
          (* The [+ 1] accounts for the ['.'] between path components. *)
          length + 1 + module_name_length name)
      in
      fun { canonical_path; local_name; obj_name } ->
        static_length
        + canonical_path_length canonical_path
        + module_name_length local_name
        + String.length (Module_name.Unique.to_string obj_name)
    ;;

    let add builder { canonical_path; local_name; obj_name } =
      let open Literals in
      let obj_name = Module_name.Unique.to_name ~loc:Loc.none obj_name in
      String_builder.add_string builder canonical_prefix;
      add_canonical_path builder canonical_path;
      String_builder.add_string builder canonical_suffix;
      String_builder.add_string builder (Module_name.to_string local_name);
      String_builder.add_string builder alias_separator;
      String_builder.add_string builder (Module_name.to_string obj_name);
      String_builder.add_string builder alias_suffix
    ;;
  end

  type t =
    { aliases : Alias.t list
    ; shadowed : Module_name.t list
    ; instances : Parameterised_instances.t
    }

  let add_shadowed builder shadowed =
    let open Literals in
    String_builder.add_string builder shadowed_prefix;
    String_builder.add_string builder (Module_name.to_string shadowed);
    String_builder.add_string builder shadowed_definition_suffix;
    String_builder.add_string builder shadowed_deprecation
  ;;

  let to_ml =
    let static_length =
      let open Literals in
      String.length shadowed_prefix
      + String.length shadowed_definition_suffix
      + String.length shadowed_deprecation
    in
    let shadowed_length shadowed =
      let name_length = String.length (Module_name.to_string shadowed) in
      static_length + name_length
    in
    let total_length { aliases; shadowed; instances } =
      let length = String.length Literals.header in
      let length =
        List.fold_left aliases ~init:length ~f:(fun length alias ->
          length + Alias.length alias)
      in
      let length =
        List.fold_left shadowed ~init:length ~f:(fun length shadowed ->
          length + shadowed_length shadowed)
      in
      length + Parameterised_instances.ml_source_length instances
    in
    fun ({ aliases; shadowed; instances } as t) ->
      let builder = String_builder.create (total_length t) in
      String_builder.add_string builder Literals.header;
      List.iter aliases ~f:(Alias.add builder);
      List.iter shadowed ~f:(add_shadowed builder);
      Parameterised_instances.add_ml_source builder instances;
      String_builder.build_exact_exn builder
  ;;

  let of_modules project modules group instances =
    let aliases =
      Modules.Group.for_alias group
      |> List.map ~f:(fun (local_name, m) ->
        let canonical_path = Modules.With_vlib.canonical_path modules m in
        let obj_name = Module.obj_name m in
        { Alias.local_name; canonical_path; obj_name })
    in
    let shadowed =
      if Dune_project.dune_version project < (3, 5)
      then []
      else (
        let lib_interface = Modules.Group.lib_interface group in
        match Module.kind lib_interface with
        | Alias _ -> []
        | _ -> [ Module.name (Modules.Group.alias group) ])
    in
    { aliases; shadowed; instances }
  ;;
end

let build_alias_module cctx group =
  let alias_module = Modules.Group.alias group in
  let* () =
    let alias_file =
      let open Action_builder.O in
      let+ instances = Compilation_context.instances cctx in
      let project = Compilation_context.scope cctx |> Scope.project in
      let modules = Compilation_context.modules cctx in
      Alias_module.of_modules project modules group instances |> Alias_module.to_ml
    in
    let dir = Compilation_context.dir cctx in
    let sctx = Compilation_context.super_context cctx in
    Super_context.add_rule
      ~loc:Loc.none
      sctx
      ~dir
      (let file = Option.value_exn (Module.file alias_module ~ml_kind:Impl) in
       Action_builder.write_file_dyn (Path.as_in_build_dir_exn file) alias_file)
  in
  let cctx = Compilation_context.for_alias_module cctx alias_module in
  build_module_rules cctx alias_module
;;

let root_source entries =
  let b = Buffer.create 128 in
  List.iter entries ~f:(fun name ->
    Printf.bprintf
      b
      "module %s = %s\n"
      (Module_name.to_string name)
      (Module_name.to_string name));
  Buffer.contents b
;;

let build_root_module cctx root_module =
  let for_ = Compilation_context.for_ cctx in
  let sctx = Compilation_context.super_context cctx in
  let entries =
    match Compilation_context.user_written_requires cctx with
    | Some requires_compile -> Root_module.entries sctx ~requires_compile ~for_
    | None -> Code_error.raise "root module without user-written dependencies" []
  in
  let cctx = Compilation_context.for_root_module cctx root_module in
  let file = Option.value_exn (Module.file root_module ~ml_kind:Impl) in
  let dir = Compilation_context.dir cctx in
  let* () =
    Super_context.add_rule
      ~loc:Loc.none
      sctx
      ~dir
      (let target = Path.as_in_build_dir_exn file in
       Action_builder.write_file_dyn
         target
         (let open Action_builder.O in
          let+ entries = entries in
          root_source entries))
  in
  build_module_rules cctx root_module
;;

let build_all cctx =
  let for_wrapped_compat = lazy (Compilation_context.for_wrapped_compat cctx) in
  let modules = Compilation_context.modules cctx in
  let module_rules =
    Modules.With_vlib.fold_no_vlib_with_aliases
      modules
      ~init:[]
      ~normal:(fun x acc -> `Normal x :: acc)
      ~alias:(fun group acc -> `Alias group :: acc)
  in
  let build =
    Memo.parallel_iter module_rules ~f:(function
      | `Alias group -> build_alias_module cctx group
      | `Normal m ->
        (match Module.kind m with
         | Alias _ -> assert false
         | Root -> build_root_module cctx m
         | Wrapped_compat ->
           let cctx = Lazy.force for_wrapped_compat in
           build_module_rules cctx m
         | _ ->
           let cctx =
             if Modules.With_vlib.is_stdlib_alias modules m
             then
               (* XXX it would probably be simpler if the flags were just for this
                  module in the definition of the stanza *)
               Compilation_context.for_alias_module cctx m
             else cctx
           in
           build_module_rules cctx m))
  in
  match Compilation_context.for_ cctx, module_rules with
  | Ocaml, _ | Melange, [] -> build
  | Melange, _ :: _ ->
    let* () = build in
    melange_all_alias cctx
;;

let with_empty_intf ~sctx ~dir module_ =
  let name =
    Module.file module_ ~ml_kind:Impl
    |> Option.value_exn
    |> Path.set_extension ~ext:Filename.Extension.mli
  in
  let rule =
    Action_builder.write_file
      (Path.as_in_build_dir_exn name)
      "(* Auto-generated by Dune *)"
  in
  let+ () = Super_context.add_rule sctx ~dir rule in
  Module.add_file module_ Ml_kind.Intf (Module.File.make Dialect.ocaml name)
;;
