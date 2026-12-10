open Import
open Memo.O
module Gen_rules = Build_config.Gen_rules

let ( ++ ) = Path.Build.relative
let mld_ext = Filename.Extension.of_string_exn ".mld"
let odocl_ext = Filename.Extension.of_string_exn ".odocl"

type target =
  | Lib of Lib.Local.t
  | Pkg of Package.Name.t

let add_rule sctx =
  let dir = Super_context.context sctx |> Context.build_dir in
  Super_context.add_rule sctx ~dir
;;

module Paths = struct
  let odoc_support_dirname = "odoc.support"
  let root (context : Context.t) = Path.Build.relative (Context.build_dir context) "_doc"

  let parent_id = function
    | Lib lib -> Odoc_scope.lib_parent_id lib
    | Pkg pkg -> Odoc_scope.pkg_parent_id pkg
  ;;

  let add_parent_id base m = base ++ parent_id m
  let odoc_root ctx = root ctx ++ "_odoc"
  let pages_odoc_root ctx = root ctx ++ "_odoc_pages"

  let odocs ctx m =
    match m with
    | Lib _ -> add_parent_id (odoc_root ctx) m
    | Pkg _ -> add_parent_id (pages_odoc_root ctx) m
  ;;

  let html_root ctx = root ctx ++ "_html"
  let markdown_root ctx = root ctx ++ "_markdown"
  let odocl_root ctx = root ctx ++ "_odocls"
  let html ctx m = add_parent_id (html_root ctx) m
  let markdown ctx m = add_parent_id (markdown_root ctx) m
  let odocl ctx m = add_parent_id (odocl_root ctx) m
  let index ctx pkg = odocl ctx (Pkg pkg) ++ "index.odoc-index"
  let sidebar ctx pkg = odocl ctx (Pkg pkg) ++ "sidebar.odoc-sidebar"
  let gen_mld_dir ctx pkg = root ctx ++ "_mlds" ++ Package.Name.to_string pkg
  let odoc_support ctx = html_root ctx ++ odoc_support_dirname
  let toplevel_index ctx = html_root ctx ++ "index.html"
  let toplevel_index_odoc ctx = pages_odoc_root ctx ++ "page-index.odoc"
  let toplevel_index_odocl ctx = odocl_root ctx ++ "page-index.odocl"
  let markdown_index ctx = markdown_root ctx ++ "index.md"
end

let module_odoc_file ~odoc_dir m =
  let name =
    Module_name.Unique.artifact_filename (Module.obj_name m) ~ext:Filename.Extension.odoc
  in
  odoc_dir ++ Filename.to_string name
;;

module Output_format = struct
  type t =
    | Html
    | Json
    | Markdown

  let all = [ Html; Json; Markdown ]
  let iter ~f = Memo.parallel_iter all ~f

  let extension = function
    | Html -> ".html"
    | Json -> ".html.json"
    | Markdown -> ".md"
  ;;

  let args = function
    | Html -> Command.Args.empty
    | Json -> A "--as-json"
    | Markdown -> Command.Args.empty
  ;;

  let alias t ~dir =
    match t with
    | Html -> Alias.make Alias0.doc ~dir
    | Json -> Alias.make Alias0.doc_json ~dir
    | Markdown -> Alias.make Alias0.doc_markdown ~dir
  ;;

  let toplevel_index_path format ctx =
    let base = Paths.toplevel_index ctx in
    match format with
    | Html -> base
    | Json -> Path.Build.extend_basename base ~suffix:Filename.json
    | Markdown -> Paths.markdown_index ctx
  ;;
end

let output_dir_for_format ctx format target =
  match (format : Output_format.t) with
  | Html | Json -> Paths.html ctx target
  | Markdown -> Paths.markdown ctx target
;;

module Artifact = struct
  type t =
    { odoc_file : Path.Build.t
    ; target : target
    }

  let make ~target odoc_file = { odoc_file; target }
  let odoc_file t = t.odoc_file

  (* A path under which the [env] stanzas setting the odoc flags of the
     artifact are looked up. The odoc files of libraries are not in their
     source directory, so we use the directory of the library instead. *)
  let flags_for t =
    match t.target with
    | Lib lib -> Obj_dir.dir (Lib.Local.obj_dir lib)
    | Pkg _ -> t.odoc_file
  ;;

  let basename t =
    Path.Build.basename t.odoc_file |> Filename.remove_extension |> Filename.to_string
  ;;

  (* Path of the odoc file in the directory of its target. Pages can be in a
     subdirectory, as in [guide/page-intro.odoc]. *)
  let in_target_dir ctx t =
    Path.drop_prefix_exn
      (Path.build t.odoc_file)
      ~prefix:(Path.build (Paths.odocs ctx t.target))
  ;;

  let odocl_file ctx t =
    Path.Local.set_extension (in_target_dir ctx t) ~ext:odocl_ext
    |> Path.Build.append_local (Paths.odocl ctx t.target)
  ;;

  (* The pages of packages and the landing pages of libraries. odoc names them
     [page-<name>.odoc], which is not the name of a module. *)
  let is_page t = String.starts_with (basename t) ~prefix:"page-"

  let output_file ctx (output : Output_format.t) t =
    let basename = basename t in
    let suffix = Filename.of_string_exn (Output_format.extension output) in
    match t.target with
    | Lib _ when not (is_page t) ->
      (match output with
       | Html | Json ->
         Paths.html ctx t.target ++ Stdune.String.capitalize basename ++ "index"
         |> Path.Build.extend_basename ~suffix
       | Markdown ->
         Paths.markdown ctx t.target ++ Stdune.String.capitalize basename
         |> Path.Build.extend_basename ~suffix)
    | Lib _ | Pkg _ ->
      let base =
        match output with
        | Markdown -> Paths.markdown ctx t.target
        | Html | Json -> Paths.html ctx t.target
      in
      let dir = Path.Local.parent_exn (in_target_dir ctx t) in
      Path.Build.append_local base dir
      ++ (basename |> String.drop_prefix ~prefix:"page-" |> Option.value_exn)
      |> Path.Build.extend_basename ~suffix
  ;;

  let package t =
    match t.target with
    | Pkg pkg -> Some pkg
    | Lib lib -> Lib_info.package (Lib.Local.info lib)
  ;;
end

module Dep : sig
  (** [format_alias output ctx target] returns the alias that depends on all
      targets produced by odoc for [target] in output format [output]. *)
  val format_alias : Output_format.t -> Context.t -> target -> Alias.t

  (** [deps ctx pkg libraries] returns all odoc dependencies of [libraries]. If
      [libraries] are all part of a package [pkg], then the odoc dependencies of
      the package are also returned*)
  val deps
    :  Context.t
    -> Package.Name.t option
    -> Lib.t list Resolve.t
    -> unit Action_builder.t

  (*** [setup_deps ctx target odocs] Adds [odocs] as dependencies for [target].
    These dependencies may be used using the [deps] function *)
  val setup_deps : Context.t -> target -> Path.Set.t -> unit Memo.t
end = struct
  let format_alias f ctx m = Output_format.alias f ~dir:(output_dir_for_format ctx f m)
  let alias = Alias.make (Alias.Name.of_string ".odoc-all")

  let deps ctx pkg requires =
    let open Action_builder.O in
    let* libs = Resolve.read requires in
    Action_builder.deps
      (let init =
         match pkg with
         | Some p -> Dep.Set.singleton (Dep.alias (alias ~dir:(Paths.odocs ctx (Pkg p))))
         | None -> Dep.Set.empty
       in
       List.fold_left libs ~init ~f:(fun acc (lib : Lib.t) ->
         match Lib.Local.of_lib lib with
         | None -> acc
         | Some lib ->
           let dir = Paths.odocs ctx (Lib lib) in
           let alias = alias ~dir in
           Dep.Set.add acc (Dep.alias alias)))
  ;;

  let alias ctx m = alias ~dir:(Paths.odocs ctx m)

  let setup_deps ctx m files =
    Rules.Produce.Alias.add_deps (alias ctx m) (Action_builder.path_set files)
  ;;
end

let odoc_ext = ".odoc"

let odoc_files_in_dirs dirs =
  let predicate =
    Glob.matching_extensions [ Filename.Extension.odoc ] |> Predicate_lang.Glob.of_glob
  in
  Command.Args.Hidden_deps
    (List.fold_left dirs ~init:Dune_engine.Dep.Set.empty ~f:(fun deps dir ->
       File_selector.of_predicate_lang ~dir predicate
       |> Dune_engine.Dep.file_selector
       |> Dune_engine.Dep.Set.add deps))
;;

module Mld : sig
  type t

  val create : path:Path.Build.t -> in_doc:Path.Local.t -> t
  val odoc_file : doc_dir:Path.Build.t -> t -> Path.Build.t
  val source : t -> Path.Build.t
  val parent_id : pkg:Package.Name.t -> t -> string
  val odoc_input : gen_mld_dir:Path.Build.t -> t -> Path.Build.t
end = struct
  (** The [(documentation (files ...))] stanza allows with the [as] keyword to
      distinguish the input file and its path in the documentation, such as
      [guide/intro.mld]. *)
  type t =
    { path : Path.Build.t
    ; in_doc : Path.Local.t
    }

  let create ~path ~in_doc = { path; in_doc }
  let dir { in_doc; _ } = Path.Local.parent_exn in_doc

  let odoc_file ~doc_dir ({ in_doc; _ } as t) =
    let name = Path.Local.basename in_doc |> Filename.remove_extension in
    Path.Build.append_local doc_dir (dir t)
    ++ sprintf "page-%s%s" (Filename.to_string name) odoc_ext
  ;;

  let source { path; _ } = path
  let parent_id ~pkg t = Odoc_scope.pkg_page_parent_id pkg ~dir:(dir t)

  (* With [--parent-id], odoc names the output after the basename of its
     input, so a renamed page is compiled from a copy in [gen_mld_dir]. *)
  let odoc_input ~gen_mld_dir { path; in_doc } =
    if Filename.equal (Path.Build.basename path) (Path.Local.basename in_doc)
    then path
    else Path.Build.append_local gen_mld_dir in_doc
  ;;
end

module Asset : sig
  type t

  val create : path:Path.Build.t -> in_doc:Path.Local.t -> t
  val source : t -> Path.Build.t
  val in_doc : t -> Path.Local.t
  val name : t -> string
  val parent_id : pkg:Package.Name.t -> t -> string
  val odoc_file : doc_dir:Path.Build.t -> t -> Path.Build.t
  val html_file : html_dir:Path.Build.t -> t -> Path.Build.t
end = struct
  (** Any file of the [(documentation (files ...))] stanza that is not a page.
      odoc names the asset after [--name], so a renamed asset does not need a
      copy, unlike pages. *)
  type t =
    { path : Path.Build.t
    ; in_doc : Path.Local.t
    }

  let create ~path ~in_doc = { path; in_doc }
  let source { path; _ } = path
  let in_doc { in_doc; _ } = in_doc
  let name { in_doc; _ } = Path.Local.basename in_doc |> Filename.to_string
  let dir { in_doc; _ } = Path.Local.parent_exn in_doc
  let parent_id ~pkg t = Odoc_scope.pkg_page_parent_id pkg ~dir:(dir t)

  let odoc_file ~doc_dir t =
    Path.Build.append_local doc_dir (dir t) ++ sprintf "asset-%s%s" (name t) odoc_ext
  ;;

  let html_file ~html_dir { in_doc; _ } = Path.Build.append_local html_dir in_doc
end

module Flags = struct
  type warnings = Dune_env.Odoc.warnings =
    | Fatal
    | Nonfatal

  type t = { warnings : warnings }

  let default = { warnings = Nonfatal }

  let get ~dir =
    Env_stanza_db.value ~default ~dir ~f:(fun config ->
      match config.odoc.warnings with
      | None -> Memo.return None
      | Some warnings -> Memo.return (Some { warnings }))
    |> Action_builder.of_memo
  ;;
end

let odoc_base_flags quiet build_dir =
  let open Action_builder.O in
  let+ conf = Flags.get ~dir:build_dir in
  match conf.warnings with
  | Fatal ->
    (* if quiet has been passed, we're running odoc on an external
       artifact (e.g. stdlib.cmti) - so no point in warn-error *)
    if quiet then Command.Args.S [] else A "--warn-error"
  | Nonfatal -> S []
;;

let odoc_dev_tool_exe_path_building_if_necessary () =
  let open Action_builder.O in
  let path = Path.build (Pkg_dev_tool.exe_path Odoc) in
  let+ () = Action_builder.path path in
  Ok path
;;

let odoc_program sctx dir =
  let open Action_builder.O in
  let* lock_dir_exists =
    Action_builder.of_memo
      (match Config.get Compile_time.lock_dev_tools with
       | `Enabled -> Memo.return true
       | `Disabled ->
         (* even if lock_dev_tools is disabled, there might be a lock dir
            created by `dune tools install odoc` *)
         let path = Lock_dir.dev_tool_external_lock_dir Odoc in
         Fs_memo.dir_exists (Path.Outside_build_dir.External path))
  in
  match lock_dir_exists with
  | true -> odoc_dev_tool_exe_path_building_if_necessary ()
  | false ->
    Super_context.resolve_program
      sctx
      ~dir
      ~where:Original_path
      "odoc"
      ~loc:None
      ~hint:"opam install odoc"
;;

let run_odoc sctx ~dir command ~quiet ~flags_for args =
  let build_dir = Super_context.context sctx |> Context.build_dir in
  let program = odoc_program sctx build_dir in
  let base_flags =
    let open Action_builder.O in
    let* () = Action_builder.return () in
    match flags_for with
    | None -> Action_builder.return Command.Args.empty
    | Some path -> odoc_base_flags quiet path
  in
  let deps = Action_builder.env_var (Env.Var.of_string "ODOC_SYNTAX") in
  let open Action_builder.With_targets.O in
  Action_builder.with_no_targets deps
  >>> Command.run_dyn_prog
        ~dir
        ~sandbox:Sandbox_config.needs_sandboxing
        program
        [ A command; Dyn base_flags; S args ]
;;

let module_deps (m : Module.t) ~odoc_dir ~(dep_graphs : Dep_graph.Ml_kind.t) =
  Action_builder.dyn_paths_unit
    (let open Action_builder.O in
     let+ deps =
       let graphs =
         if Module.has m ~ml_kind:Intf then dep_graphs.intf else dep_graphs.impl
       in
       Dep_graph.deps_of graphs m
     in
     List.map deps ~f:(fun m -> Path.build (module_odoc_file ~odoc_dir m)))
;;

let compile_module
      sctx
      ~odoc_dir
      ~obj_dir
      (m : Module.t)
      ~includes:(file_deps, iflags)
      ~dep_graphs
      ~parent_id
      ~for_
  =
  let odoc_file = module_odoc_file ~odoc_dir m in
  let cmti_file =
    Obj_dir.Module.cmti_file
      ~cm_kind:
        (match for_ with
         | Compilation_mode.Ocaml -> Ocaml Cmi
         | Melange -> Melange Cmi)
      obj_dir
      m
  in
  let+ () =
    let action_with_targets =
      let doc_dir = Path.build odoc_dir in
      let run_odoc =
        run_odoc
          sctx
          ~dir:doc_dir
          "compile"
          ~quiet:false
          ~flags_for:(Some cmti_file)
          [ A "-I"
          ; Path doc_dir
          ; iflags
          ; A "--output-dir"
          ; Path (Path.build (Paths.odoc_root (Super_context.context sctx)))
          ; As [ "--parent-id"; parent_id ]
          ; Hidden_targets [ odoc_file ]
          ; Dep (Path.build cmti_file)
          ]
      in
      let open Action_builder.With_targets.O in
      Action_builder.with_no_targets file_deps
      >>> Action_builder.with_no_targets (module_deps m ~odoc_dir ~dep_graphs)
      >>> run_odoc
    in
    add_rule sctx action_with_targets
  in
  m, odoc_file
;;

let compile_mld sctx (m : Mld.t) ~includes ~doc_dir ~pkg =
  let ctx = Super_context.context sctx in
  let odoc_file = Mld.odoc_file m ~doc_dir in
  let odoc_input = Mld.odoc_input m ~gen_mld_dir:(Paths.gen_mld_dir ctx pkg) in
  let run_odoc =
    run_odoc
      sctx
      ~dir:(Path.build doc_dir)
      "compile"
      ~quiet:false
      ~flags_for:(Some (Mld.source m))
      [ Command.Args.dyn includes
      ; A "--output-dir"
      ; Path (Path.build (Paths.pages_odoc_root ctx))
      ; As [ "--parent-id"; Mld.parent_id ~pkg m ]
      ; Hidden_targets [ odoc_file ]
      ; Dep (Path.build odoc_input)
      ]
  in
  let+ () = add_rule sctx run_odoc in
  odoc_file
;;

let compile_asset sctx (a : Asset.t) ~doc_dir ~pkg =
  let ctx = Super_context.context sctx in
  let odoc_file = Asset.odoc_file a ~doc_dir in
  let run_odoc =
    (* [compile-asset] does not read the asset and emits no warnings, so it
       does not take [--warn-error]. *)
    run_odoc
      sctx
      ~dir:(Path.build doc_dir)
      "compile-asset"
      ~quiet:false
      ~flags_for:None
      [ A "--name"
      ; A (Asset.name a)
      ; A "--output-dir"
      ; Path (Path.build (Paths.pages_odoc_root ctx))
      ; As [ "--parent-id"; Asset.parent_id ~pkg a ]
      ; Hidden_targets [ odoc_file ]
      ]
  in
  let+ () = add_rule sctx run_odoc in
  odoc_file
;;

let asset_artifact ctx ~pkg asset =
  Asset.odoc_file asset ~doc_dir:(Paths.odocs ctx (Pkg pkg))
  |> Artifact.make ~target:(Pkg pkg)
;;

let odoc_include_flags ctx requires =
  Resolve.args
    (let open Resolve.O in
     let+ paths =
       let+ libs = requires in
       List.fold_left libs ~init:Path.Set.empty ~f:(fun paths lib ->
         match Lib.Local.of_lib lib with
         | None -> paths
         | Some lib -> Path.Set.add paths (Path.build (Paths.odocs ctx (Lib lib))))
       |> Path.Set.to_list
     in
     Command.Args.S
       (odoc_files_in_dirs paths
        :: List.concat_map paths ~f:(fun dir -> [ Command.Args.A "-I"; Path dir ])))
;;

let odoc_link_flags ctx pkg ~doc_deps requires =
  Resolve.args
    (let open Resolve.O in
     let+ libs = requires in
     let tree name dir = Command.Args.Concat (":", [ A name; Path (Path.build dir) ]) in
     let page_tree p =
       [ Command.Args.A "-P"; tree (Package.Name.to_string p) (Paths.odocs ctx (Pkg p)) ]
     in
     let pkg_flags =
       match pkg with
       | None -> []
       | Some p ->
         page_tree p
         @ [ Command.Args.A "--current-package"; A (Package.Name.to_string p) ]
         @ List.concat_map doc_deps ~f:page_tree
     in
     let lib_flags, lib_dirs =
       (* Instances of a parameterised library share its odoc directory *)
       List.filter_map libs ~f:Lib.Local.of_lib
       |> List.map ~f:(fun lib ->
         Paths.odocs ctx (Lib lib), Lib.name (Lib.Local.to_lib lib))
       |> Path.Build.Map.of_list_reduce ~f:(fun name _ -> name)
       |> Path.Build.Map.to_list_map ~f:(fun dir name ->
         [ Command.Args.A "-L"; tree (Lib_name.to_string name) dir ], dir)
       |> List.split
     in
     let dirs = List.map ~f:Path.build lib_dirs in
     Command.Args.S (odoc_files_in_dirs dirs :: (pkg_flags @ List.concat lib_flags)))
;;

let link_odoc_rules sctx (odoc_file : Artifact.t) ~pkg ~doc_deps ~page_odocs ~requires =
  let ctx = Super_context.context sctx in
  let deps = Dep.deps ctx pkg requires in
  let dir = Path.build (Path.Build.parent_exn (Artifact.odocl_file ctx odoc_file)) in
  let run_odoc =
    run_odoc
      sctx
      ~dir
      "link"
      ~quiet:false
      ~flags_for:(Some (Artifact.flags_for odoc_file))
      [ odoc_link_flags ctx pkg ~doc_deps requires
      ; Hidden_deps (Dune_engine.Dep.Set.of_files (List.map page_odocs ~f:Path.build))
      ; A "-o"
      ; Target (Artifact.odocl_file ctx odoc_file)
      ; Dep (Path.build (Artifact.odoc_file odoc_file))
      ]
  in
  add_rule
    sctx
    (let open Action_builder.With_targets.O in
     Action_builder.with_no_targets deps >>> run_odoc)
;;

let lib_name lib = Lib_name.to_string (Lib.name (Lib.Local.to_lib lib))

(* The landing pages generated by dune have the content of those of odoc's
   driver. *)
let add_module_list b modules =
  match List.filter modules ~f:(fun m -> Module.visibility m = Visibility.Public) with
  | [] -> Buffer.add_string b "No module."
  | modules ->
    Buffer.add_string b "{!modules:";
    List.map modules ~f:(fun m -> Module_name.to_string (Module.name m))
    |> List.sort ~compare:String.compare
    |> List.iter ~f:(Printf.bprintf b " %s");
    Buffer.add_string b "}\n"
;;

let library_index ~lib modules =
  let b = Buffer.create 256 in
  Buffer.add_string b "@toc_status hidden\n@order_category libraries\n";
  Printf.bprintf b "{0 Library [%s]}\n" (lib_name lib);
  add_module_list b modules;
  Buffer.add_char b '\n';
  Buffer.contents b
;;

(* A library of a package has a landing page at [<pkg>/<lib>/index], unless
   the package installs a page there. As in odoc's driver, it is compiled
   with the modules of the library. *)
let has_landing_page sctx lib =
  match Lib_info.status (Lib.Local.info lib) with
  | Public (_, pkg) ->
    let+ mlds = Packages.mlds sctx (Package.name pkg) in
    let in_doc = Path.Local.of_string (lib_name lib ^ "/index.mld") in
    not
      (List.exists mlds ~f:(fun (mld : Doc_sources.mld) ->
         Path.Local.equal mld.in_doc in_doc))
  | Installed_private _ | Installed _ | Private _ -> Memo.return false
;;

let landing_page_odoc_file ctx lib = Paths.odocs ctx (Lib lib) ++ "page-index.odoc"

let compile_landing_page sctx lib modules =
  let ctx = Super_context.context sctx in
  let odoc_dir = Paths.odocs ctx (Lib lib) in
  let mld = odoc_dir ++ "index.mld" in
  let* () = add_rule sctx (Action_builder.write_file mld (library_index ~lib modules)) in
  run_odoc
    sctx
    ~dir:(Path.build odoc_dir)
    "compile"
    ~quiet:false
    ~flags_for:None
    [ A "--output-dir"
    ; Path (Path.build (Paths.odoc_root ctx))
    ; As [ "--parent-id"; Paths.parent_id (Lib lib) ]
    ; Hidden_targets [ landing_page_odoc_file ctx lib ]
    ; Dep (Path.build mld)
    ]
  |> add_rule sctx
;;

(* The implementation of a module of a library of a package, compiled from its
   [.cmt] file. As in odoc's driver, its source is rendered at [source_id],
   which is [<pkg>/src/<lib>/<path of the source in the library>]. The source of an alias module is
   generated by dune and is not rendered, but odoc needs its implementation to
   link the sources of the modules of a wrapped library to each other. *)
type impl =
  { cmt : Path.Build.t
  ; source : Path.t
  ; source_id : string option
  }

let module_impl lib ~obj_dir ~for_ m =
  let cm_kind : Lib_mode.Cm_kind.t =
    match (for_ : Compilation_mode.t) with
    | Ocaml -> Ocaml Cmi
    | Melange -> Melange Cmi
  in
  match
    ( Lib_info.status (Lib.Local.info lib)
    , Obj_dir.Module.cmt_file obj_dir m ~ml_kind:Impl ~cm_kind
    , Module.source_without_pp m ~ml_kind:Impl )
  with
  | Public (_, pkg), Some cmt, Some source ->
    (match Module.kind m with
     | Impl ->
       let source_id =
         sprintf
           "%s/src/%s/%s"
           (Odoc_scope.pkg_parent_id (Package.name pkg))
           (lib_name lib)
           (Path.drop_prefix_exn
              source
              ~prefix:(Path.build (Lib_info.src_dir (Lib.Local.info lib)))
            |> Path.Local.to_string)
       in
       Some { cmt; source; source_id = Some source_id }
     | Alias _ -> Some { cmt; source; source_id = None }
     | Intf_only | Virtual | Impl_vmodule | Wrapped_compat | Root | Parameter -> None)
  | _ -> None
;;

let impl_odoc_file ~odoc_dir { cmt; _ } =
  let name = Path.Build.basename cmt |> Filename.remove_extension in
  odoc_dir ++ sprintf "impl-%s%s" (Filename.to_string name) odoc_ext
;;

let compile_impl
      sctx
      ~odoc_dir
      ~includes:(file_deps, iflags)
      ~(dep_graphs : Dep_graph.Ml_kind.t)
      ~parent_id
      m
      impl
  =
  let ctx = Super_context.context sctx in
  let odoc_file = impl_odoc_file ~odoc_dir impl in
  let+ () =
    let module_deps =
      Action_builder.dyn_paths_unit
        (let open Action_builder.O in
         let+ deps = Dep_graph.deps_of dep_graphs.impl m in
         List.map (m :: deps) ~f:(fun m -> Path.build (module_odoc_file ~odoc_dir m)))
    in
    let run_odoc =
      run_odoc
        sctx
        ~dir:(Path.build odoc_dir)
        "compile-impl"
        ~quiet:false
        ~flags_for:(Some impl.cmt)
        [ A "-I"
        ; Path (Path.build odoc_dir)
        ; iflags
        ; A "--output-dir"
        ; Path (Path.build (Paths.odoc_root ctx))
        ; As [ "--parent-id"; parent_id ]
        ; As
            (match impl.source_id with
             | None -> []
             | Some source_id -> [ "--source-id"; source_id ])
        ; Hidden_targets [ odoc_file ]
        ; Dep (Path.build impl.cmt)
        ]
    in
    let open Action_builder.With_targets.O in
    Action_builder.with_no_targets file_deps
    >>> Action_builder.with_no_targets module_deps
    >>> run_odoc
    |> add_rule sctx
  in
  m, odoc_file
;;

let setup_library_odoc_rules sctx (local_lib : Lib.Local.t) =
  let ctx = Super_context.context sctx in
  let info = Lib.Local.info local_lib in
  let odoc_dir = Paths.odocs ctx (Lib local_lib) in
  let for_ =
    Lib_info.modes info
    |> Compilation_mode.Set.of_lib_mode_set
    |> Compilation_mode.Set.for_merlin
  in
  let* cctx = Lib_rules.compile_context_of_local_lib sctx local_lib ~for_ in
  let obj_dir = Compilation_context.obj_dir cctx in
  let* () =
    let* has_landing_page = has_landing_page sctx local_lib in
    if has_landing_page
    then
      Compilation_context.modules cctx
      |> Modules.With_vlib.drop_vlib
      |> Modules.entry_modules
      |> compile_landing_page sctx local_lib
    else Memo.return ()
  in
  let* includes =
    let+ requires = Compilation_context.requires_compile cctx in
    let odoc_include_flags = Command.Args.memo (odoc_include_flags ctx requires) in
    Dep.deps ctx None requires, odoc_include_flags
  in
  Compilation_context.modules cctx
  |> Modules.With_vlib.drop_vlib
  |> Modules.fold ~init:[] ~f:(fun m acc ->
    let compiled =
      compile_module
        sctx
        ~odoc_dir
        ~obj_dir
        ~includes
        ~dep_graphs:(Compilation_context.dep_graphs cctx)
        ~parent_id:(Paths.parent_id (Lib local_lib))
        ~for_
        m
    in
    match module_impl local_lib ~obj_dir ~for_ m with
    | None -> compiled :: acc
    | Some impl ->
      compile_impl
        sctx
        ~odoc_dir
        ~includes
        ~dep_graphs:(Compilation_context.dep_graphs cctx)
        ~parent_id:(Paths.parent_id (Lib local_lib))
        m
        impl
      :: compiled
      :: acc)
  |> Memo.all_concurrently
  >>| Path.Set.of_list_map ~f:(fun (_, p) -> Path.build p)
  >>= Dep.setup_deps ctx (Lib local_lib)
;;

let is_documentation_relevant lib =
  (* Filter out implementations of virtual modules. *)
  match Lib.implements lib with
  | None -> Memo.return true
  | Some implements ->
    let+ implements = implements in
    (match Resolve.peek implements with
     | Error () -> false
     | Ok implements ->
       (match Lib.info implements |> Lib_info.kind with
        | Parameter -> true
        | Virtual | Dune_file _ -> false))
;;

let setup_lib_odoc_rules_in_dir sctx ~dir lib =
  let ctx = Super_context.context sctx in
  if Path.Build.equal (Paths.odocs ctx (Lib lib)) dir
  then setup_library_odoc_rules sctx lib
  else Memo.return ()
;;

let odoc_output_targets sctx odoc_file (out : Output_format.t) ~output_dir =
  let action =
    let command =
      match out with
      | Html | Json -> "html-targets"
      | Markdown -> "markdown-targets"
    in
    let ctx = Super_context.context sctx in
    let open Action_builder.O in
    let* odoc = odoc_program sctx output_dir in
    Command.run'
      odoc
      ~sandbox:Sandbox_config.needs_sandboxing
      ~dir:(Path.build output_dir)
      [ Command.Args.A command
      ; A "-o"
      ; Path (Path.build output_dir)
      ; Dep (Path.build (Artifact.odocl_file ctx odoc_file))
      ; Output_format.args out
      ]
  in
  Super_context.execute_action_stdout sctx ~loc:Loc.none ~dir:output_dir action
  >>| String.split_lines
  >>| List.filter ~f:(fun s -> not (String.is_empty s))
  >>| List.map ~f:(Path.Build.relative output_dir)
;;

let html_generate_args sctx ~search_db ~html_root ~odoc_support_path odoc_file out =
  let ctx = Super_context.context sctx in
  let search_args =
    match search_db with
    | None -> Command.Args.empty
    | Some search_db ->
      Sherlodoc.odoc_args sctx ~search_db ~dir_sherlodoc_dot_js:html_root
  in
  let sidebar_args =
    match Artifact.package odoc_file with
    | None -> Command.Args.empty
    | Some pkg ->
      Command.Args.S [ A "--sidebar"; Dep (Path.build (Paths.sidebar ctx pkg)) ]
  in
  [ search_args
  ; sidebar_args
  ; Command.Args.A "-o"
  ; Path (Path.build html_root)
  ; A "--support-uri"
  ; Path (Path.build odoc_support_path)
  ; A "--theme-uri"
  ; Path (Path.build odoc_support_path)
  ; Dep (Path.build (Artifact.odocl_file ctx odoc_file))
  ; Output_format.args out
  ]
;;

let setup_generate sctx ~search_db odoc_file out =
  let ctx = Super_context.context sctx in
  let odoc_support_path = Paths.odoc_support ctx in
  let command, output_dir, args =
    match out with
    | Output_format.Markdown ->
      ( "markdown-generate"
      , Paths.markdown_root ctx
      , [ Command.Args.A "-o"
        ; Path (Path.build (Paths.markdown_root ctx))
        ; Dep (Path.build (Artifact.odocl_file ctx odoc_file))
        ] )
    | Html | Json ->
      let html_root = Paths.html_root ctx in
      ( "html-generate"
      , html_root
      , html_generate_args sctx ~search_db ~html_root ~odoc_support_path odoc_file out )
  in
  let* targets =
    match out with
    | Markdown -> odoc_output_targets sctx odoc_file out ~output_dir
    | Html | Json -> Memo.return [ Artifact.output_file ctx out odoc_file ]
  in
  let run_odoc =
    run_odoc sctx ~dir:(Path.build output_dir) command ~quiet:false ~flags_for:None args
    |> Action_builder.With_targets.add ~file_targets:targets
  in
  add_rule sctx run_odoc
;;

let setup_generate_module_html_and_json sctx ~search_db odoc_file =
  let ctx = Super_context.context sctx in
  let odoc_support_path = Paths.odoc_support ctx in
  let html_root = Paths.html_root ctx in
  let run_odoc out =
    run_odoc
      sctx
      ~dir:(Path.build html_root)
      "html-generate"
      ~quiet:false
      ~flags_for:None
      (html_generate_args
         sctx
         ~search_db:(Some search_db)
         ~html_root
         ~odoc_support_path
         odoc_file
         out)
  in
  let dir = Artifact.output_file ctx Html odoc_file |> Path.Build.parent_exn in
  let rule =
    Action_builder.progn [ run_odoc Html; run_odoc Json ]
    |> Action_builder.With_targets.add_directories ~directory_targets:[ dir ]
  in
  add_rule sctx rule
;;

let setup_generate_html_and_json sctx ~search_db odoc_file =
  match odoc_file.Artifact.target with
  | Lib _ when not (Artifact.is_page odoc_file) ->
    setup_generate_module_html_and_json sctx ~search_db odoc_file
  | Lib _ | Pkg _ ->
    let* () = setup_generate sctx ~search_db:(Some search_db) odoc_file Html in
    setup_generate sctx ~search_db:(Some search_db) odoc_file Json
;;

let setup_generate_asset sctx ~pkg asset =
  let ctx = Super_context.context sctx in
  let html_root = Paths.html_root ctx in
  let odocl = Artifact.odocl_file ctx (asset_artifact ctx ~pkg asset) in
  run_odoc
    sctx
    ~dir:(Path.build html_root)
    "html-generate-asset"
    ~quiet:false
    ~flags_for:None
    [ A "-o"
    ; Path (Path.build html_root)
    ; A "--asset-unit"
    ; Dep (Path.build odocl)
    ; Dep (Path.build (Asset.source asset))
    ; Hidden_targets [ Asset.html_file asset ~html_dir:(Paths.html ctx (Pkg pkg)) ]
    ]
  |> add_rule sctx
;;

let setup_generate_markdown sctx odoc_file =
  setup_generate sctx ~search_db:None odoc_file Markdown
;;

let setup_support_files_rule sctx ~dir =
  let ctx = Super_context.context sctx in
  run_odoc
    sctx
    ~dir:(Path.build (Context.build_dir ctx))
    "support-files"
    ~quiet:false
    ~flags_for:None
    [ A "-o"; Path (Path.build dir) ]
  |> Action_builder.With_targets.add_directories ~directory_targets:[ dir ]
  |> add_rule sctx
;;

let sp = Printf.sprintf

module Toplevel_index = struct
  type item =
    { name : string
    ; version : Package_version.t option
    ; link : string
    }

  let of_packages packages output_format =
    Package.Name.Map.to_list_map packages ~f:(fun name package ->
      let name = Package.Name.to_string name in
      let extension =
        match (output_format : Output_format.t) with
        | Markdown -> "md"
        | Html | Json -> "html"
      in
      { name; version = Package.version package; link = sp "%s/index.%s" name extension })
  ;;

  let string_to_json s = `String s
  let list_to_json ~f l = `List (List.map ~f l)

  let option_to_json ~f = function
    | None -> `Null
    | Some x -> f x
  ;;

  let item_to_json { name; version; link } =
    `Assoc
      [ "name", string_to_json name
      ; ( "version"
        , Option.map ~f:Package_version.to_string version
          |> option_to_json ~f:string_to_json )
      ; "link", string_to_json link
      ]
  ;;

  (** This format is public API. *)
  let to_json items = `Assoc [ "packages", list_to_json items ~f:item_to_json ]

  let json t = Json.to_string (to_json t)

  let markdown t =
    let b = Buffer.create 256 in
    Buffer.add_string b "# OCaml Package Documentation\n\n";
    List.iter t ~f:(fun { name; version; link } ->
      Buffer.add_string b (sp "- [%s](%s)" name link);
      (match version with
       | None -> ()
       | Some v -> Buffer.add_string b (sp " (version %s)" (Package_version.to_string v)));
      Buffer.add_char b '\n');
    Buffer.contents b
  ;;
end

let setup_toplevel_index_rule sctx output =
  let* packages = Dune_load.packages () in
  let index = Toplevel_index.of_packages packages output in
  let ctx = Super_context.context sctx in
  let path = Output_format.toplevel_index_path output ctx in
  match output with
  | Html ->
    let html_root = Path.build (Paths.html_root ctx) in
    let odoc_support = Path.build (Paths.odoc_support ctx) in
    run_odoc
      sctx
      ~dir:html_root
      "html-generate"
      ~quiet:false
      ~flags_for:None
      [ A "-o"
      ; Path html_root
      ; A "--support-uri"
      ; Path odoc_support
      ; A "--theme-uri"
      ; Path odoc_support
      ; Dep (Path.build (Paths.toplevel_index_odocl ctx))
      ; Hidden_targets [ path ]
      ]
    |> add_rule sctx
  | Json -> add_rule sctx (Action_builder.write_file path (Toplevel_index.json index))
  | Markdown ->
    add_rule sctx (Action_builder.write_file path (Toplevel_index.markdown index))
;;

let libs_of_pkg ctx ~pkg =
  let* { Scope.DB.Lib_entry.Set.libraries; _ } =
    Scope.DB.lib_entries_of_package ctx pkg
  in
  Memo.List.filter libraries ~f:(fun lib ->
    is_documentation_relevant (Lib.Local.to_lib lib))
;;

let entry_modules_by_lib sctx lib =
  let info = Lib.Local.info lib in
  let for_merlin =
    Compilation_mode.Set.of_lib_mode_set (Lib_info.modes info)
    |> Compilation_mode.Set.for_merlin
  in
  Dir_contents.modules_of_local_lib sctx lib ~for_:for_merlin >>| Modules.entry_modules
;;

let lib_impls sctx lib =
  let for_ =
    Lib_info.modes (Lib.Local.info lib)
    |> Compilation_mode.Set.of_lib_mode_set
    |> Compilation_mode.Set.for_merlin
  in
  let obj_dir = Lib.Local.obj_dir lib in
  let+ modules = Dir_contents.modules_of_local_lib sctx lib ~for_ in
  Modules.fold modules ~init:[] ~f:(fun m acc ->
    match module_impl lib ~obj_dir ~for_ m with
    | None -> acc
    | Some impl -> impl :: acc)
;;

let impl_artifact ctx lib impl =
  impl_odoc_file ~odoc_dir:(Paths.odocs ctx (Lib lib)) impl
  |> Artifact.make ~target:(Lib lib)
;;

let entry_modules sctx ~pkg =
  let* l =
    Super_context.context sctx
    |> Context.name
    |> libs_of_pkg ~pkg
    >>| List.filter ~f:(fun lib ->
      Lib.Local.info lib |> Lib_info.status |> Lib_info.Status.is_private |> not)
  in
  let+ l =
    Memo.parallel_map l ~f:(fun l ->
      let+ m = entry_modules_by_lib sctx l in
      l, m)
  in
  Lib.Local.Map.of_list_exn l
;;

let default_index_mld ctx pkg =
  { Doc_sources.path = Paths.gen_mld_dir ctx pkg ++ "index.mld"
  ; in_doc = Path.Local.of_string "index.mld"
  }
;;

(* As in odoc's driver, the sources of a package have a landing page, unless
   the package installs a page there. *)
let sources_index_mld ctx pkg =
  { Doc_sources.path = Paths.gen_mld_dir ctx pkg ++ "src/index.mld"
  ; in_doc = Path.Local.of_string "src/index.mld"
  }
;;

let sources_index ~pkg =
  sprintf
    "@order_category source\n\
     {0 Sources}\n\
     This contains the rendered source for [%s]. Use the sidebar to navigate them.\n"
    (Package.Name.to_string pkg)
;;

let has_sources sctx pkg =
  let* libs = Super_context.context sctx |> Context.name |> libs_of_pkg ~pkg in
  Memo.List.exists libs ~f:(fun lib ->
    lib_impls sctx lib
    >>| List.exists ~f:(fun { source_id; _ } -> Option.is_some source_id))
;;

let check_mlds_no_dupes ~pkg ~mlds =
  match
    List.rev_map mlds ~f:(fun (mld : Doc_sources.mld) ->
      Path.Local.to_string mld.in_doc, mld)
    |> String.Map.of_list
  with
  | Ok m -> m
  | Error (_, mld1, mld2) ->
    let path_to_string (mld : Doc_sources.mld) =
      Path.to_string_maybe_quoted (Path.build mld.path)
    in
    User_error.raise
      [ Pp.textf
          "Package %s has two mld's with the same basename %s, %s"
          (Package.Name.to_string pkg)
          (path_to_string mld1)
          (path_to_string mld2)
      ]
;;

let mlds sctx pkg =
  let+ mlds = Packages.mlds sctx pkg in
  List.partition_map mlds ~f:(fun (mld : Doc_sources.mld) ->
    if Filename.Extension.Or_empty.check (Path.Local.extension mld.in_doc) mld_ext
    then Left mld
    else Right mld)
;;

(* The pages of a package, with their path in the documentation. *)
let package_pages sctx pkg =
  let ctx = Super_context.context sctx in
  let target = Pkg pkg in
  let+ mlds =
    let+ mlds, _ = mlds sctx pkg
    and+ has_sources = has_sources sctx pkg in
    let mlds = check_mlds_no_dupes ~pkg ~mlds in
    let mlds =
      String.Map.update mlds "index.mld" ~f:(function
        | None -> Some (default_index_mld ctx pkg)
        | Some _ as s -> s)
    in
    if has_sources
    then
      String.Map.update mlds "src/index.mld" ~f:(function
        | None -> Some (sources_index_mld ctx pkg)
        | Some _ as s -> s)
    else mlds
  in
  String.Map.to_list_map mlds ~f:(fun _ { Doc_sources.path; in_doc } ->
    ( in_doc
    , Mld.create ~path ~in_doc
      |> Mld.odoc_file ~doc_dir:(Paths.odocs ctx target)
      |> Artifact.make ~target ))
;;

let odoc_artefacts sctx target =
  let ctx = Super_context.context sctx in
  let dir = Paths.odocs ctx target in
  match target with
  | Pkg pkg -> package_pages sctx pkg >>| List.map ~f:snd
  | Lib lib ->
    let+ modules = entry_modules_by_lib sctx lib
    and+ has_landing_page = has_landing_page sctx lib in
    let modules =
      List.map modules ~f:(fun m ->
        module_odoc_file ~odoc_dir:dir m |> Artifact.make ~target)
    in
    if has_landing_page
    then Artifact.make ~target (landing_page_odoc_file ctx lib) :: modules
    else modules
;;

let check_assets_no_dupes ~pkg assets =
  match
    List.map assets ~f:(fun (asset : Doc_sources.mld) ->
      Path.Local.to_string asset.in_doc, asset)
    |> String.Map.of_list
  with
  | Ok _ -> ()
  | Error (in_doc, asset1, asset2) ->
    let path_to_string asset =
      Path.to_string_maybe_quoted (Path.build asset.Doc_sources.path)
    in
    User_error.raise
      [ Pp.textf
          "Package %s has two assets installed as %s: %s and %s."
          (Package.Name.to_string pkg)
          in_doc
          (path_to_string asset1)
          (path_to_string asset2)
      ]
;;

let package_assets sctx pkg =
  let+ _, assets = mlds sctx pkg in
  check_assets_no_dupes ~pkg assets;
  List.map assets ~f:(fun { Doc_sources.path; in_doc } -> Asset.create ~path ~in_doc)
;;

let package_odocs sctx pkg =
  let ctx = Super_context.context sctx in
  let+ pages = odoc_artefacts sctx (Pkg pkg)
  and+ assets = package_assets sctx pkg in
  List.map pages ~f:Artifact.odoc_file
  @ List.map assets ~f:(fun asset -> Artifact.odoc_file (asset_artifact ctx ~pkg asset))
;;

(* The [:with-doc] dependencies of [pkg] that are other packages of the
   workspace. odoc rejects a page tree given twice with [-P]. *)
let doc_deps pkg =
  let+ packages = Dune_load.packages () in
  match Package.Name.Map.find packages pkg with
  | None -> []
  | Some package ->
    Package.doc_depends package
    |> List.filter ~f:(fun dep ->
      (not (Package.Name.equal dep pkg)) && Package.Name.Map.mem packages dep)
    |> Package.Name.Set.of_list
    |> Package.Name.Set.to_list
;;

(* The [:with-doc] dependencies of [pkg] and the odoc files that its links may
   reference: the pages and assets of [pkg] and of these dependencies. *)
let page_trees sctx pkg =
  let* doc_deps = doc_deps pkg in
  let+ page_odocs = Memo.List.concat_map (pkg :: doc_deps) ~f:(package_odocs sctx) in
  doc_deps, page_odocs
;;

let setup_lib_odocl_rules_def =
  let module Input = struct
    module Super_context = Super_context.As_memo_key

    type t = Super_context.t * Lib.Local.t * Lib.t list Resolve.t

    let equal (sc1, l1, r1) (sc2, l2, r2) =
      Super_context.equal sc1 sc2
      && Lib.Local.equal l1 l2
      && Resolve.equal (List.equal Lib.equal) r1 r2
    ;;

    let hash (sc, l, r) =
      Poly.hash
        (Super_context.hash sc, Lib.Local.hash l, Resolve.hash (List.hash Lib.hash) r)
    ;;

    let to_dyn _ = Dyn.Opaque
  end
  in
  let f (sctx, lib, requires) =
    let* odocs =
      let ctx = Super_context.context sctx in
      let+ odocs = odoc_artefacts sctx (Lib lib)
      and+ impls = lib_impls sctx lib in
      odocs @ List.map impls ~f:(impl_artifact ctx lib)
    in
    let pkg = Lib_info.package (Lib.Local.info lib) in
    let* doc_deps, page_odocs =
      match pkg with
      | None -> Memo.return ([], [])
      | Some pkg -> page_trees sctx pkg
    in
    Memo.parallel_iter odocs ~f:(fun odoc ->
      let requires =
        if Artifact.is_page odoc
        then Resolve.return [ Lib.Local.to_lib lib ]
        else requires
      in
      link_odoc_rules sctx ~pkg ~doc_deps ~page_odocs ~requires odoc)
  in
  Memo.With_implicit_output.create
    "setup_library_odocls_rules"
    ~implicit_output:Rules.implicit_output
    ~input:(module Input)
    f
;;

let setup_lib_odocl_rules sctx lib ~requires =
  Memo.With_implicit_output.exec setup_lib_odocl_rules_def (sctx, lib, requires)
;;

let setup_pkg_rules_def memo_name f =
  let module Input = struct
    module Super_context = Super_context.As_memo_key

    type t = Super_context.t * Package.Name.t * Compilation_mode.t

    let equal (s1, p1, c1) (s2, p2, c2) =
      Package.Name.equal p1 p2
      && Super_context.equal s1 s2
      && Compilation_mode.equal c1 c2
    ;;

    let hash = Tuple.T3.hash Super_context.hash Package.Name.hash Poly.hash
    let to_dyn (_, package, _) = Package.Name.to_dyn package
  end
  in
  Memo.With_implicit_output.create
    memo_name
    ~input:(module Input)
    ~implicit_output:Rules.implicit_output
    f
;;

let setup_pkg_sidebar_rules sctx ~pkg odocs =
  let ctx = Super_context.context sctx in
  let dir = Path.build (Paths.odocl ctx (Pkg pkg)) in
  let odocls =
    List.map odocs ~f:(fun odoc -> Path.build (Artifact.odocl_file ctx odoc))
  in
  let* () =
    run_odoc
      sctx
      ~dir
      "compile-index"
      ~quiet:false
      ~flags_for:None
      [ A "-o"; Target (Paths.index ctx pkg); Deps odocls ]
    |> add_rule sctx
  in
  run_odoc
    sctx
    ~dir
    "sidebar-generate"
    ~quiet:false
    ~flags_for:None
    [ A "-o"; Target (Paths.sidebar ctx pkg); Dep (Path.build (Paths.index ctx pkg)) ]
  |> add_rule sctx
;;

let setup_pkg_odocl_rules_def =
  let f (sctx, pkg, for_) =
    let* libs = Super_context.context sctx |> Context.name |> libs_of_pkg ~pkg in
    let* requires =
      let libs = (libs :> Lib.t list) in
      Lib.closure libs ~linking:false ~for_
    in
    let* () = Memo.parallel_iter libs ~f:(setup_lib_odocl_rules sctx ~requires)
    and* pkg_odocs =
      let* pkg_odocs = odoc_artefacts sctx (Pkg pkg) in
      let* assets =
        let ctx = Super_context.context sctx in
        package_assets sctx pkg >>| List.map ~f:(asset_artifact ctx ~pkg)
      in
      let* doc_deps, page_odocs = page_trees sctx pkg in
      let pkg = Some pkg in
      let+ () =
        Memo.parallel_iter (pkg_odocs @ assets) ~f:(fun odoc ->
          link_odoc_rules sctx ~pkg ~doc_deps ~page_odocs ~requires odoc)
      in
      pkg_odocs
    and* lib_odocs =
      Memo.parallel_map libs ~f:(fun lib -> odoc_artefacts sctx (Lib lib))
    in
    setup_pkg_sidebar_rules sctx ~pkg (pkg_odocs @ List.concat lib_odocs)
  in
  setup_pkg_rules_def "setup-package-odocls-rules" f
;;

let setup_pkg_odocl_rules sctx ~pkg ~for_ : unit Memo.t =
  Memo.With_implicit_output.exec setup_pkg_odocl_rules_def (sctx, pkg, for_)
;;

let out_file ctx (output : Output_format.t) odoc = Artifact.output_file ctx output odoc

let out_files ctx (output : Output_format.t) odocs =
  let extra_files =
    match output with
    | Html -> [ Path.build (Paths.odoc_support ctx) ]
    | Json -> []
    | Markdown -> []
  in
  Path.build (Output_format.toplevel_index_path output ctx)
  :: List.rev_append
       extra_files
       (List.map odocs ~f:(fun odoc -> Path.build (out_file ctx output odoc)))
;;

let add_format_alias_deps ctx format target odocs =
  match (format : Output_format.t) with
  | Markdown ->
    (* skip alias deps for markdown since package directories are directory targets *)
    Memo.return ()
  | Html | Json ->
    let paths = out_files ctx format odocs in
    Rules.Produce.Alias.add_deps
      (Dep.format_alias format ctx target)
      (Action_builder.paths paths)
;;

let setup_lib_html_rules_def =
  let module Input = struct
    module Super_context = Super_context.As_memo_key

    type t = Super_context.t * Lib.Local.t

    let equal (sc1, l1) (sc2, l2) = Super_context.equal sc1 sc2 && Lib.Local.equal l1 l2
    let hash = Tuple.T2.hash Super_context.hash Lib.Local.hash
    let to_dyn _ = Dyn.Opaque
  end
  in
  let f (sctx, lib) =
    let ctx = Super_context.context sctx in
    let target = Lib lib in
    let* odocs = odoc_artefacts sctx target in
    let* () = add_format_alias_deps ctx Html target odocs in
    add_format_alias_deps ctx Json target odocs
  in
  Memo.With_implicit_output.create
    "setup-library-html-rules"
    ~implicit_output:Rules.implicit_output
    ~input:(module Input)
    f
;;

let search_db_for_lib sctx lib =
  let target = Lib lib in
  let ctx = Super_context.context sctx in
  let dir = Paths.html ctx target in
  let* odocs = odoc_artefacts sctx target in
  let odocls = List.map odocs ~f:(Artifact.odocl_file ctx) in
  Sherlodoc.search_db sctx ~dir ~external_odocls:[] odocls
;;

let source_output_file ctx (output : Output_format.t) source_id =
  let suffix = Filename.of_string_exn (Output_format.extension output) in
  Paths.html_root ctx ++ source_id |> Path.Build.extend_basename ~suffix
;;

let setup_generate_source sctx ~search_db lib impl =
  let ctx = Super_context.context sctx in
  let html_root = Paths.html_root ctx in
  let odoc_support = Path.build (Paths.odoc_support ctx) in
  let odocl = Artifact.odocl_file ctx (impl_artifact ctx lib impl) in
  let sidebar_args =
    match Lib_info.package (Lib.Local.info lib) with
    | None -> Command.Args.empty
    | Some pkg ->
      Command.Args.S [ A "--sidebar"; Dep (Path.build (Paths.sidebar ctx pkg)) ]
  in
  Output_format.iter ~f:(fun out ->
    match out, impl.source_id with
    | Markdown, _ | _, None -> Memo.return ()
    | (Html | Json), Some source_id ->
      let output_file = source_output_file ctx out source_id in
      let* () =
        run_odoc
          sctx
          ~dir:(Path.build html_root)
          "html-generate-source"
          ~quiet:false
          ~flags_for:None
          [ Sherlodoc.odoc_args sctx ~search_db ~dir_sherlodoc_dot_js:html_root
          ; sidebar_args
          ; A "-o"
          ; Path (Path.build html_root)
          ; A "--support-uri"
          ; Path odoc_support
          ; A "--theme-uri"
          ; Path odoc_support
          ; A "--impl"
          ; Dep (Path.build odocl)
          ; Dep impl.source
          ; Output_format.args out
          ; Hidden_targets [ output_file ]
          ]
        |> add_rule sctx
      in
      Rules.Produce.Alias.add_deps
        (Dep.format_alias out ctx (Lib lib))
        (Action_builder.path (Path.build output_file)))
;;

let setup_lib_html_rules sctx ~search_db lib =
  let target = Lib lib in
  let* odocs = odoc_artefacts sctx target in
  let* () =
    Memo.parallel_iter odocs ~f:(fun odoc ->
      setup_generate_html_and_json sctx ~search_db odoc)
  in
  let* () =
    lib_impls sctx lib
    >>= Memo.parallel_iter ~f:(setup_generate_source sctx ~search_db lib)
  in
  Memo.With_implicit_output.exec setup_lib_html_rules_def (sctx, lib)
;;

(* odoc decides where the HTML of an asset goes, and the references to the
   asset are resolved to that path, so an asset conflicting with another output
   cannot be moved and is rejected. *)
let check_no_html_clash ctx ~pkg ~pages ~lib_odocs ~impls ~search_db assets =
  let html_dir = Paths.html ctx (Pkg pkg) in
  List.iter assets ~f:(fun asset ->
    let file = Asset.html_file asset ~html_dir in
    let page =
      List.find pages ~f:(fun (_, page) ->
        List.exists [ Output_format.Html; Json ] ~f:(fun format ->
          Path.Build.equal file (Artifact.output_file ctx format page)))
    in
    let module_ =
      List.find_map lib_odocs ~f:(fun (odoc : Artifact.t) ->
        let dir = Artifact.output_file ctx Html odoc |> Path.Build.parent_exn in
        match odoc.target with
        | Lib lib
          when (not (Artifact.is_page odoc)) && Path.Build.is_descendant file ~of_:dir ->
          Some (Path.Build.basename dir, Lib.name (Lib.Local.to_lib lib))
        | Lib _ | Pkg _ -> None)
    in
    let source =
      List.find_map impls ~f:(fun { source; source_id; _ } ->
        match source_id with
        | Some source_id
          when Path.Build.equal file (source_output_file ctx Html source_id) ->
          Some source
        | Some _ | None -> None)
    in
    let conflict =
      match page, module_ with
      | Some (in_doc, _), _ ->
        Some (sprintf "conflicts with the page %s" (Path.Local.to_string in_doc))
      | None, Some (module_, lib) ->
        Some
          (sprintf
             "is inside the documentation of the module %s of the library %s"
             (Filename.to_string module_)
             (Lib_name.to_string lib))
      | None, None ->
        (match source with
         | Some source ->
           Some
             (sprintf
                "conflicts with the rendered source of %s"
                (Path.drop_optional_build_context source |> Path.to_string_maybe_quoted))
         | None ->
           if Path.Build.equal file search_db
           then Some "conflicts with the search database of the package"
           else None)
    in
    Option.iter conflict ~f:(fun conflict ->
      User_error.raise
        [ Pp.textf
            "Package %s has an asset %s that %s."
            (Package.Name.to_string pkg)
            (Path.Local.to_string (Asset.in_doc asset))
            conflict
        ]))
;;

let setup_pkg_html_rules_def =
  let f (sctx, pkg, _for_) =
    let ctx = Super_context.context sctx in
    let* libs = Context.name ctx |> libs_of_pkg ~pkg in
    let dir = Paths.html ctx (Pkg pkg) in
    let* pkg_odocs = odoc_artefacts sctx (Pkg pkg) in
    let* lib_odocs =
      Memo.List.concat_map libs ~f:(fun lib -> odoc_artefacts sctx (Lib lib))
    in
    let all_odocs = pkg_odocs @ lib_odocs in
    let* search_db =
      let odocls = List.map all_odocs ~f:(Artifact.odocl_file ctx) in
      Sherlodoc.search_db sctx ~dir ~external_odocls:[] odocls
    in
    let* () = Memo.parallel_iter libs ~f:(setup_lib_html_rules sctx ~search_db) in
    let* () =
      Memo.parallel_iter pkg_odocs ~f:(setup_generate_html_and_json ~search_db sctx)
    in
    let* assets = package_assets sctx pkg in
    let* () =
      let+ pages = package_pages sctx pkg
      and+ impls = Memo.List.concat_map libs ~f:(lib_impls sctx) in
      check_no_html_clash ctx ~pkg ~pages ~lib_odocs ~impls ~search_db assets
    in
    let* () = Memo.parallel_iter assets ~f:(setup_generate_asset sctx ~pkg) in
    let asset_files =
      List.map assets ~f:(fun asset -> Path.build (Asset.html_file asset ~html_dir:dir))
    in
    let* () = add_format_alias_deps ctx Html (Pkg pkg) all_odocs in
    let* () = add_format_alias_deps ctx Json (Pkg pkg) all_odocs in
    Output_format.iter ~f:(fun format ->
      match format with
      | Output_format.Markdown -> Memo.return ()
      | Html | Json ->
        Rules.Produce.Alias.add_deps
          (Dep.format_alias format ctx (Pkg pkg))
          (Action_builder.paths asset_files))
  in
  setup_pkg_rules_def "setup-package-html-rules" f
;;

let setup_pkg_html_rules sctx ~pkg ~for_ : unit Memo.t =
  Memo.With_implicit_output.exec setup_pkg_html_rules_def (sctx, pkg, for_)
;;

let setup_lib_markdown_rules sctx lib =
  let target = Lib lib in
  let* () =
    match Lib_info.package (Lib.Local.info lib) with
    | Some _ -> Memo.return ()
    | None ->
      odoc_artefacts sctx target
      >>= Memo.parallel_iter ~f:(fun odoc -> setup_generate_markdown sctx odoc)
  in
  let ctx = Super_context.context sctx in
  odoc_artefacts sctx (Lib lib) >>= add_format_alias_deps ctx Markdown target
;;

let setup_pkg_markdown_rules sctx ~pkg =
  let ctx = Super_context.context sctx in
  let* libs = Context.name ctx |> libs_of_pkg ~pkg in
  let* all_odocs =
    let* pkg_odocs = odoc_artefacts sctx (Pkg pkg) in
    let+ lib_odocs =
      Memo.List.concat_map libs ~f:(fun lib -> odoc_artefacts sctx (Lib lib))
    in
    pkg_odocs @ lib_odocs
  in
  let* () =
    if List.is_empty all_odocs
    then Memo.return ()
    else (
      let pkg_markdown_dir = Paths.markdown ctx (Pkg pkg) in
      let markdown_root = Paths.markdown_root ctx in
      let actions =
        List.map all_odocs ~f:(fun odoc ->
          run_odoc
            sctx
            ~dir:(Path.build markdown_root)
            "markdown-generate"
            ~quiet:false
            ~flags_for:None
            [ Command.Args.A "-o"
            ; Command.Args.Path (Path.build markdown_root)
            ; Command.Args.Dep (Path.build (Artifact.odocl_file ctx odoc))
            ])
      in
      let rule =
        Action_builder.progn actions
        |> Action_builder.With_targets.add_directories
             ~directory_targets:[ pkg_markdown_dir ]
      in
      add_rule sctx rule)
  in
  let* () = Memo.parallel_iter libs ~f:(setup_lib_markdown_rules sctx) in
  add_format_alias_deps ctx Markdown (Pkg pkg) all_odocs
;;

let setup_package_aliases_format sctx (pkg : Package.t) (output : Output_format.t) =
  let ctx = Super_context.context sctx in
  let name = Package.name pkg in
  let alias =
    let pkg_dir = Package.dir pkg in
    let dir = Path.Build.append_source (Context.build_dir ctx) pkg_dir in
    Output_format.alias output ~dir
  in
  match (output : Output_format.t) with
  | Markdown ->
    let directory_target = Paths.markdown ctx (Pkg name) in
    let toplevel_index = Paths.markdown_index ctx in
    let deps =
      let open Action_builder.O in
      let+ () = Action_builder.path (Path.build directory_target)
      and+ () = Action_builder.path (Path.build toplevel_index) in
      ()
    in
    Rules.Produce.Alias.add_deps alias deps
  | Html | Json ->
    let libs =
      Context.name ctx |> libs_of_pkg ~pkg:name >>| List.map ~f:(fun lib -> Lib lib)
    in
    let deps =
      let open Action_builder.O in
      let* libs = Action_builder.of_memo libs in
      Pkg name :: libs
      |> List.map ~f:(Dep.format_alias output ctx)
      |> Dune_engine.Dep.Set.of_list_map ~f:(fun f -> Dune_engine.Dep.alias f)
      |> Action_builder.deps
    in
    Rules.Produce.Alias.add_deps alias deps
;;

let setup_package_aliases sctx (pkg : Package.t) =
  Output_format.iter ~f:(setup_package_aliases_format sctx pkg)
;;

let default_index ~pkg ~mlds entry_modules =
  let b = Buffer.create 512 in
  let pkg = Package.Name.to_string pkg in
  Printf.bprintf b "{0 %s}\n\n\n" pkg;
  String.Map.iter mlds ~f:(fun { Doc_sources.in_doc; _ } ->
    let page, _mld_ext = Path.Local.split_extension in_doc in
    Printf.bprintf b "\n{!/%s/%s}\n" pkg (Path.Local.to_string page));
  if not (Lib.Local.Map.is_empty entry_modules)
  then (
    Buffer.add_string b "{1 API}\n\n";
    Lib.Local.Map.to_list entry_modules
    |> List.sort ~compare:(fun (x, _) (y, _) -> String.compare (lib_name x) (lib_name y))
    |> List.iter ~f:(fun (lib, modules) ->
      Printf.bprintf b "{2 Library %s}\n" (lib_name lib);
      add_module_list b modules;
      Buffer.add_char b '\n');
    Buffer.add_char b '\n');
  Buffer.contents b
;;

let copy_renamed_mlds ~sctx ~ctx pkg mlds =
  (* The [files] field of the [documentation] stanza can rename a page, as in
     [(foo.mld as index.mld)]. With [--parent-id], odoc does not accept [-o]
     and names the output [page-<basename of the input>.odoc], so a renamed
     page is compiled from a copy that has its new name. The copy lives in
     [_doc/_mlds/<pkg>], whose rules are produced by [package_mlds]. *)
  let gen_mld_dir = Paths.gen_mld_dir ctx pkg in
  String.Map.values mlds
  |> Memo.parallel_iter ~f:(fun { Doc_sources.path; in_doc } ->
    let copy = Mld.odoc_input ~gen_mld_dir (Mld.create ~path ~in_doc) in
    if Path.Build.equal copy path
    then Memo.return ()
    else add_rule sctx (Action_builder.copy ~src:(Path.build path) ~dst:copy))
;;

let package_mlds =
  let memo =
    Memo.create
      "package-mlds"
      ~input:(module Super_context.As_memo_key.And_package_name)
      (fun (sctx, pkg) ->
         Rules.collect (fun () ->
           let* mlds, _assets = mlds sctx pkg in
           let mlds = check_mlds_no_dupes ~pkg ~mlds in
           let ctx = Super_context.context sctx in
           let* () = copy_renamed_mlds ~sctx ~ctx pkg mlds in
           let* with_sources =
             let* has_sources = has_sources sctx pkg in
             if (not has_sources) || String.Map.mem mlds "src/index.mld"
             then Memo.return mlds
             else (
               let ({ Doc_sources.path = gen_mld; _ } as index) =
                 sources_index_mld ctx pkg
               in
               let+ () =
                 add_rule sctx (Action_builder.write_file gen_mld (sources_index ~pkg))
               in
               String.Map.set mlds "src/index.mld" index)
           in
           if String.Map.mem mlds "index.mld"
           then Memo.return with_sources
           else (
             let ({ Doc_sources.path = gen_mld; _ } as index) =
               default_index_mld ctx pkg
             in
             let* entry_modules = entry_modules sctx ~pkg in
             let+ () =
               add_rule
                 sctx
                 (Action_builder.write_file
                    gen_mld
                    (default_index ~pkg ~mlds entry_modules))
             in
             String.Map.set with_sources "index.mld" index)))
  in
  fun sctx ~pkg -> Memo.exec memo (sctx, pkg)
;;

let setup_package_odoc_rules sctx ~pkg =
  let* mlds = package_mlds sctx ~pkg >>| fst in
  let ctx = Super_context.context sctx in
  (* CR-someday jeremiedimino: it is weird that we drop the [Package.t] and go
     back to a package name here. Need to try and change that one day. *)
  let* odocs =
    String.Map.values mlds
    |> Memo.parallel_map ~f:(fun { Doc_sources.path; in_doc } ->
      compile_mld
        sctx
        (Mld.create ~path ~in_doc)
        ~pkg
        ~doc_dir:(Paths.odocs ctx (Pkg pkg))
        ~includes:(Action_builder.return []))
  and* asset_odocs =
    package_assets sctx pkg
    >>= Memo.parallel_map ~f:(fun asset ->
      compile_asset sctx asset ~pkg ~doc_dir:(Paths.odocs ctx (Pkg pkg)))
  in
  Path.Set.of_list_map ~f:Path.build (odocs @ asset_odocs) |> Dep.setup_deps ctx (Pkg pkg)
;;

let gen_project_rules sctx project =
  Dune_project.packages project
  |> Dune_lang.Package_name.Map.to_seq
  |> Memo.parallel_iter_seq ~f:(fun (_, (pkg : Package.t)) ->
    (* setup @doc to build the correct html for the package *)
    setup_package_aliases sctx pkg)
;;

let setup_private_library_doc_alias sctx ~scope ~dir (l : Library.t) =
  match l.visibility with
  | Public _ -> Memo.return ()
  | Private _ ->
    let ctx = Super_context.context sctx in
    let* lib =
      let src_dir = Path.drop_optional_build_context_src_exn (Path.build dir) in
      Lib.DB.find_lib_id_even_when_hidden
        (Scope.libs scope)
        (Local (Library.to_lib_id ~src_dir l))
      >>| Option.value_exn
    in
    (match
       Lib.info lib
       |> Lib_info.modes
       |> Compilation_mode.Set.of_lib_mode_set
       |> Compilation_mode.Set.to_list
     with
     | [] -> Memo.return ()
     | _ :: _ ->
       let lib = Lib (Lib.Local.of_lib_exn lib) in
       Rules.Produce.Alias.add_deps
         (Alias.make ~dir Alias0.private_doc)
         (lib |> Dep.format_alias Html ctx |> Dune_engine.Dep.alias |> Action_builder.dep))
;;

(* The landing page of the documentation lists the packages of the workspace,
   as in odoc's driver. It belongs to no package, so it has no parent id and
   is compiled with [-o]. *)
let setup_toplevel_index_odoc_rules sctx =
  let ctx = Super_context.context sctx in
  let dir = Paths.pages_odoc_root ctx in
  let mld = dir ++ "index.mld" in
  let* () =
    let* packages = Dune_load.packages () in
    let b = Buffer.create 256 in
    Buffer.add_string b "{0 List of all packages}\n";
    Package.Name.Map.iteri packages ~f:(fun name _ ->
      let name = Package.Name.to_string name in
      Printf.bprintf b "- {{!/%s/page-index}%s}\n" name name);
    add_rule sctx (Action_builder.write_file mld (Buffer.contents b))
  in
  run_odoc
    sctx
    ~dir:(Path.build dir)
    "compile"
    ~quiet:false
    ~flags_for:None
    [ A "-o"; Target (Paths.toplevel_index_odoc ctx); Dep (Path.build mld) ]
  |> add_rule sctx
;;

let setup_toplevel_index_odocl_rules sctx =
  let ctx = Super_context.context sctx in
  let* packages = Dune_load.packages () >>| Package.Name.Map.keys in
  let* page_odocs = Memo.List.concat_map packages ~f:(package_odocs sctx) in
  run_odoc
    sctx
    ~dir:(Path.build (Paths.odocl_root ctx))
    "link"
    ~quiet:false
    ~flags_for:None
    [ S
        (List.concat_map packages ~f:(fun pkg ->
           [ Command.Args.A "-P"
           ; Concat
               ( ":"
               , [ A (Package.Name.to_string pkg)
                 ; Path (Path.build (Paths.odocs ctx (Pkg pkg)))
                 ] )
           ]))
    ; Hidden_deps (Dune_engine.Dep.Set.of_files (List.map page_odocs ~f:Path.build))
    ; A "-o"
    ; Target (Paths.toplevel_index_odocl ctx)
    ; Dep (Path.build (Paths.toplevel_index_odoc ctx))
    ]
  |> add_rule sctx
;;

let has_rules ?(directory_targets = Path.Build.Map.empty) m =
  let+ rules = Rules.collect_unit (fun () -> m) in
  let directory_targets =
    Path.Build.Map.union
      directory_targets
      (Rules.directory_targets rules)
      ~f:(fun _ loc _ -> Some loc)
  in
  Gen_rules.make ~directory_targets (Memo.return rules)
;;

let with_package pkg ~f =
  let pkg = Package.Name.of_string pkg in
  let* packages = Dune_load.packages () in
  match Package.Name.Map.find packages pkg with
  | Some pkg -> has_rules (f pkg)
  | None -> Memo.return Gen_rules.no_rules
;;

let gen_rules sctx ~dir rest =
  match rest with
  | [] -> Memo.return (Build_config.Gen_rules.make_empty ~dir Subdir_set.all)
  | [ "_html" ] ->
    let ctx = Super_context.context sctx in
    let directory_targets = Path.Build.Map.singleton (Paths.odoc_support ctx) Loc.none in
    has_rules
      ~directory_targets
      (Sherlodoc.sherlodoc_dot_js sctx ~dir:(Paths.html_root ctx)
       >>> setup_support_files_rule sctx ~dir:(Paths.odoc_support ctx)
       >>> setup_toplevel_index_rule sctx Html
       >>> setup_toplevel_index_rule sctx Json)
  | [ "_markdown" ] ->
    let* packages = Dune_load.packages () in
    let ctx = Super_context.context sctx in
    let all_package_dirs =
      Package.Name.Map.to_list packages
      |> List.map ~f:(fun (_, (pkg : Package.t)) ->
        let pkg_name = Package.name pkg in
        Paths.markdown ctx (Pkg pkg_name))
    in
    let directory_targets =
      List.fold_left all_package_dirs ~init:Path.Build.Map.empty ~f:(fun acc dir ->
        Path.Build.Map.set acc dir Loc.none)
    in
    has_rules
      ~directory_targets
      (let* () = setup_toplevel_index_rule sctx Markdown in
       Package.Name.Map.to_seq packages
       |> Memo.parallel_iter_seq ~f:(fun (_, (pkg : Package.t)) ->
         let pkg = Package.name pkg in
         setup_pkg_markdown_rules sctx ~pkg))
  | [ "_markdown"; _lib_unique_name_or_pkg ] ->
    (* package directories are directory targets *)
    Memo.return Gen_rules.no_rules
  | [ "_odoc_pages" ] -> has_rules (setup_toplevel_index_odoc_rules sctx)
  | [ "_odocls" ] -> has_rules (setup_toplevel_index_odocl_rules sctx)
  | [ "_mlds"; pkg ] ->
    with_package pkg ~f:(fun pkg ->
      let pkg = Package.name pkg in
      let* _mlds, rules = package_mlds sctx ~pkg in
      Rules.produce rules)
  | [ "_odoc_pages"; pkg ] ->
    with_package pkg ~f:(fun pkg -> setup_package_odoc_rules sctx ~pkg:(Package.name pkg))
  | [ "_odoc"; name ] ->
    (* A private library without a package *)
    has_rules
      (let ctx = Super_context.context sctx in
       Odoc_scope.Scope_key.find_private_lib (Context.name ctx) name
       >>= function
       | None -> Memo.return ()
       | Some lib ->
         (match Lib.Local.of_lib lib with
          | None -> Memo.return ()
          | Some lib -> setup_lib_odoc_rules_in_dir sctx ~dir lib))
  | [ "_odoc"; pkg; _ ] ->
    (* Libraries of a package *)
    with_package pkg ~f:(fun pkg ->
      let ctx = Super_context.context sctx in
      let* { Scope.DB.Lib_entry.Set.libraries; _ } =
        Scope.DB.lib_entries_of_package (Context.name ctx) (Package.name pkg)
      in
      Memo.parallel_iter libraries ~f:(setup_lib_odoc_rules_in_dir sctx ~dir))
  | [ (("_odocls" | "_html") as what); lib_unique_name_or_pkg ] ->
    has_rules
      ((* TODO we can be a better with the error handling in the case where
          lib_unique_name_or_pkg is neither a valid pkg or lnu *)
       (* jeremiedimino: why isn't [None] some kind of error here? *)
       let* lib =
         let* lib, lib_db =
           let ctx = Super_context.context sctx in
           Odoc_scope.Scope_key.of_string (Context.name ctx) lib_unique_name_or_pkg
         in
         Lib.DB.find lib_db lib >>| Option.bind ~f:Lib.Local.of_lib
       in
       let for_ =
         match lib with
         | None -> Compilation_mode.Ocaml
         | Some lib ->
           Lib.Local.info lib
           |> Lib_info.modes
           |> Compilation_mode.Set.of_lib_mode_set
           |> Compilation_mode.Set.for_merlin
       in
       let what =
         match what with
         | "_odocls" -> `Odocl
         | "_html" -> `Html
         | _ -> assert false
       in
       let setup_pkg_rules =
         match what with
         | `Odocl -> setup_pkg_odocl_rules
         | `Html -> setup_pkg_html_rules
       in
       let+ () =
         Memo.Option.iter lib ~f:(fun lib ->
           match Lib_info.status (Lib.Local.info lib) with
           | Installed _ | Installed_private _ -> Memo.return ()
           | Private (_, None) ->
             (match what with
              | `Odocl ->
                let* requires =
                  Lib.closure [ Lib.Local.to_lib lib ] ~linking:false ~for_
                in
                setup_lib_odocl_rules sctx lib ~requires
              | `Html ->
                (* lib with no package above it *)
                let* search_db = search_db_for_lib sctx lib in
                setup_lib_html_rules sctx ~search_db lib)
           | Public (_, pkg) | Private (_, Some pkg) ->
             setup_pkg_rules sctx ~pkg:(Package.name pkg) ~for_)
       and+ () =
         let* packages = Dune_load.packages () in
         Package.Name.of_string lib_unique_name_or_pkg
         |> Package.Name.Map.find packages
         |> Memo.Option.iter ~f:(fun pkg ->
           let pkg = Package.name pkg in
           setup_pkg_rules sctx ~pkg ~for_)
       in
       ())
  | _ -> Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
;;
