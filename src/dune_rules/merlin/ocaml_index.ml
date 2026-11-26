open Import
open Memo.O

let ocaml_index_dev_tool_exe_path_building_if_necessary () =
  let open Action_builder.O in
  let* path = Action_builder.of_memo (Pkg_dev_tool.exe_path Ocaml_index) in
  let path = Path.build path in
  let+ () = Action_builder.path path in
  Ok path
;;

let ocaml_index_dev_tool_exists () =
  let+ path = Lock_dir.dev_tool_external_lock_dir Ocaml_index in
  Path.external_ path |> Path.to_string |> Fpath.exists
;;

let ocaml_index sctx ~dir =
  let open Action_builder.O in
  let* exists = Action_builder.of_memo (ocaml_index_dev_tool_exists ()) in
  match exists with
  | true -> ocaml_index_dev_tool_exe_path_building_if_necessary ()
  | false ->
    Super_context.resolve_program
      sctx
      ~dir
      "ocaml-index"
      ~loc:None
      ~hint:"opam install ocaml-index"
;;

let index_file_name = "cctx.ocaml-index"

let index_path_in_obj_dir obj_dir ~for_ =
  let dir =
    match for_ with
    | Compilation_mode.Ocaml -> Obj_dir.obj_dir obj_dir
    | Melange -> Obj_dir.melange_dir obj_dir
  in
  Path.Build.relative dir index_file_name
;;

let cctx_rules cctx =
  let for_ = Compilation_context.for_ cctx in
  (* Indexing is performed by the external binary [ocaml-index] which performs
     full shape reduction to compute the actual definition of all the elements in
     the typedtree. This step is therefore dependent on all the cmts of those
     definitions are used by all the cmts of modules in this cctx. *)
  let sctx = Compilation_context.super_context cctx in
  let dir = Compilation_context.dir cctx in
  let aggregate =
    let obj_dir = Compilation_context.obj_dir cctx in
    let target = index_path_in_obj_dir obj_dir ~for_ in
    let additional_libs =
      let* () = Memo.return () in
      let scope = Compilation_context.scope cctx in
      if Dune_project.dune_version (Scope.project scope) >= (3, 17)
      then
        (* Dune language >= 3.17 correctly passes the `-H` flag to the compiler. *)
        Resolve.Memo.return Command.Args.empty
      else
        let open Resolve.Memo.O in
        let mode =
          match for_ with
          | Ocaml -> Lib_mode.Ocaml Byte
          | Melange -> Melange
        in
        let+ non_compile_libs =
          let* req_compile = Compilation_context.requires_compile cctx in
          Compilation_context.requires_link cctx
          >>| List.filter ~f:(fun l -> not (List.exists req_compile ~f:(Lib.equal l)))
        in
        Lib_flags.L.include_flags
          ~direct_libs:non_compile_libs
          ~hidden_libs:[]
          mode
          (Compilation_context.ocaml cctx).lib_config
    in
    (* Indexing depends (recursively) on [required_compile] libs:
       - These libs's cmt files should be built before indexing starts
       - If these libs are rebuilt a re-indexation is needed *)
    let other_indexes_deps =
      let open Resolve.Memo.O in
      let+ deps =
        Compilation_context.requires_compile cctx
        >>| Dep.Set.of_list_filter_map ~f:(fun lib ->
          Lib.Local.of_lib lib
          |> Option.map ~f:(fun lib ->
            Lib.Local.obj_dir lib |> index_path_in_obj_dir ~for_ |> Path.build |> Dep.file))
      in
      Command.Args.Hidden_deps deps
    in
    let context_dir =
      Compilation_context.context cctx |> Context.build_dir |> Path.build
    in
    (* Indexation also depends on the current stanza's modules *)
    let modules_deps =
      Action_builder.memoize "index-module-deps"
      @@
      let open Action_builder.O in
      let+ () = Action_builder.return () in
      let cm_kind =
        match for_ with
        | Ocaml -> Lib_mode.Cm_kind.(Ocaml Cmi)
        | Melange -> Lib_mode.Cm_kind.(Melange Cmi)
      in
      (* We only index occurrences in user-written modules *)
      let paths =
        Compilation_context.modules cctx
        |> Modules.With_vlib.drop_vlib
        |> Modules.fold_user_written ~init:[] ~f:(fun module_ acc ->
          let cmts =
            [ Ml_kind.Intf; Impl ]
            |> List.filter_map ~f:(fun ml_kind ->
              Obj_dir.Module.cmt_file obj_dir ~ml_kind ~cm_kind module_
              |> Option.map ~f:Path.build)
          in
          List.rev_append cmts acc)
      in
      Command.Args.Deps paths
    in
    Command.run_dyn_prog
      ~dir:context_dir
      (ocaml_index sctx ~dir)
      [ A "aggregate"
      ; A "-o"
      ; Target target
      ; Dyn modules_deps
      ; Dyn (Resolve.Memo.read additional_libs)
      ; Dyn (Resolve.Memo.read other_indexes_deps)
      ]
  in
  Super_context.add_rule sctx ~dir aggregate
;;

(* The indexes of one partition of the context: the workspace's, or those of
   the mounted package named. *)
let context_indexes =
  let context_indexes =
    let module Input :
      Memo.Input with type t = Context.t * Compilation_mode.t * Package.Name.t option =
    struct
      type t = Context.t * Compilation_mode.t * Package.Name.t option

      let hash =
        Tuple.T3.hash Context.hash Compilation_mode.hash (Option.hash Package.Name.hash)
      ;;

      let equal =
        Tuple.T3.equal
          Context.equal
          Compilation_mode.equal
          (Option.equal Package.Name.equal)
      ;;

      let to_dyn =
        Tuple.T3.to_dyn
          Context.to_dyn
          Compilation_mode.to_dyn
          (Dyn.option Package.Name.to_dyn)
      ;;
    end
    in
    let memo =
      Action_builder.create_memo
        "indixes"
        ~input:(module Input)
        (fun (ctx, for_, owner) ->
           (match owner with
            | None -> Dune_file.dune_files ~root:(Context.build_dir ctx)
            | Some package -> Dune_file.dune_files_of_package (Context.name ctx) package)
           >>| Dune_file.fold_static_stanzas ~init:[] ~f:(fun dune_file stanza acc ->
             let obj =
               let dir = Dune_file.output_dir dune_file in
               match Stanza.repr stanza with
               | Executables.T exes | Tests.T { exes; _ } ->
                 Some (Executables.obj_dir ~dir exes)
               | Library.T lib -> Some (Library.obj_dir ~dir lib)
               | Melange_stanzas.Emit.T melange_emit ->
                 Some
                   (Obj_dir.make_for_exe_target
                      ~dir
                      (Melange_stanzas.Emit.exe_target melange_emit))
               | _ -> None
             in
             match obj with
             | None -> acc
             | Some obj_dir -> Path.build (index_path_in_obj_dir obj_dir ~for_) :: acc)
           >>| (fun indexes -> indexes, Digest.repr (Repr.list Path.repr) indexes)
           |> Action_builder.of_memo)
    in
    Action_builder.exec_memo memo
  in
  fun ctx ~for_ ~owner -> context_indexes (ctx, for_, owner)
;;

let project_rule sctx project =
  let ctx = Super_context.context sctx in
  Memo.when_ (Context.merlin ctx) (fun () ->
    let ocaml_index_alias =
      let dir = Pkg_rules.project_output_root (Context.name ctx) project in
      Alias.make Alias0.ocaml_index ~dir
    in
    let owner = Dune_load.project_owner project in
    Rules.Produce.Alias.add_deps
      ocaml_index_alias
      (Action_builder.List.iter Compilation_mode.all ~f:(fun for_ ->
         let open Action_builder.O in
         let* indexes, _ = context_indexes ctx ~for_ ~owner in
         Action_builder.paths_existing indexes)))
;;
