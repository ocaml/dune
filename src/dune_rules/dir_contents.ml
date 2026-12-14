open Import

(* we need to convince ocamldep that we don't depend on the menhir rules *)
module Menhir = struct end
open Memo.O

let loc_of_dune_file st_dir =
  (match
     let open Option.O in
     let* dune_file = Source_tree.Dir.dune_file st_dir in
     (* TODO not really correct. we need to know the [(subdir ..)] that introduced this *)
     Source.Dune_file.path dune_file
   with
   | Some s -> s
   | None -> Path.Source.relative (Source_tree.Dir.path st_dir) "_unknown_")
  |> Path.source
  |> Loc.in_file
;;

type t =
  { kind : kind
  ; dir : Path.Build.t
  ; dir_renames : (Filename.t list * Filename.t list) list
  ; text_files : Filename.Array.Set.t
  ; copy_sources : Copy_map.sources
  ; foreign_sources : Foreign_sources.t Memo.Lazy.t
  ; mlds : (Documentation.t * Doc_sources.mld list) list Memo.Lazy.t
  ; rocq : Rocq_sources.t Memo.Lazy.t
  ; ocaml : Ml_sources.t Memo.Lazy.t
  ; melange : Ml_sources.t Memo.Lazy.t
  ; source_dir : Source_tree.Dir.t option
  }

and kind =
  | Standalone
  | Group_root of t list
  | Group_part

let empty kind ~dir ~source_dir =
  { kind
  ; dir
  ; dir_renames = []
  ; source_dir
  ; text_files = Filename.Array.Set.empty
  ; copy_sources = Path.Build.Map.empty
  ; ocaml = Memo.Lazy.of_val Ml_sources.empty
  ; melange = Memo.Lazy.of_val Ml_sources.empty
  ; mlds = Memo.Lazy.of_val []
  ; foreign_sources = Memo.Lazy.of_val Foreign_sources.empty
  ; rocq = Memo.Lazy.of_val Rocq_sources.empty
  }
;;

module Standalone_or_root = struct
  type nonrec standalone_or_root =
    { root : t
    ; subdirs : t Path.Build.Map.t
    ; rules : Rules.t
    }

  type nonrec t = { contents : standalone_or_root Memo.Lazy.t }

  let empty ~dir ~source_dir =
    { contents =
        Memo.Lazy.create ~name:"empty-dir-contents" (fun () ->
          Memo.return
            { root = empty Standalone ~dir ~source_dir
            ; rules = Rules.empty
            ; subdirs = Path.Build.Map.empty
            })
    }
  ;;

  let root t =
    let+ contents = Memo.Lazy.force t.contents in
    contents.root
  ;;

  let subdirs t =
    let+ contents = Memo.Lazy.force t.contents in
    Path.Build.Map.values contents.subdirs
  ;;

  let rules t =
    let+ contents = Memo.Lazy.force t.contents in
    contents.rules
  ;;
end

type triage =
  | Standalone_or_root of Standalone_or_root.t
  | Group_part of Path.Build.t

let dir t = t.dir
let dir_renames t = t.dir_renames
let source_dir t = t.source_dir
let rocq t = Memo.Lazy.force t.rocq

let ml =
  fun t ~for_ ->
  match for_ with
  | Compilation_mode.Ocaml -> Memo.Lazy.force t.ocaml
  | Melange -> Memo.Lazy.force t.melange
;;

let dirs t =
  match t.kind with
  | Standalone -> [ t ]
  | Group_root subs -> t :: subs
  | Group_part ->
    Code_error.raise
      "Dir_contents.dirs called on a group part"
      [ "dir", Path.Build.to_dyn t.dir ]
;;

let text_files t = t.text_files
let copy_sources t = t.copy_sources
let foreign_sources t = Memo.Lazy.force t.foreign_sources

let mlds t ~(stanza : Documentation.t) =
  let+ map = Memo.Lazy.force t.mlds in
  match
    List.find_map map ~f:(fun (stanza', x) ->
      Option.some_if (Loc.equal stanza.loc stanza'.loc) x)
  with
  | Some x -> x
  | None ->
    Code_error.raise
      "Dir_contents.mlds"
      [ "doc", Loc.to_dyn_hum stanza.loc
      ; ( "available"
        , Dyn.(list Loc.to_dyn_hum)
            (List.map map ~f:(fun ((d : Documentation.t), _) -> d.loc)) )
      ]
;;

module rec Load : sig
  val get : Super_context.t -> dir:Path.Build.t -> t Memo.t
  val triage : Super_context.t -> dir:Path.Build.t -> triage Memo.t
  val copy_origin : Super_context.t -> Copy_map.lookup
end = struct
  let copy_origin sctx path =
    let context_dir = Context.build_dir (Super_context.context sctx) in
    match Path.Build.parent path with
    | Some dir when Path.Build.is_descendant dir ~of_:context_dir ->
      let* contents = Load.get sctx ~dir in
      (match Path.Build.Map.find contents.copy_sources path with
       | Some origin -> origin
       | None -> Memo.return None)
    | None | Some _ -> Memo.return None
  ;;

  let select_deps_files ~dialects libraries =
    (* Keep non-OCaml `(select ..)` outputs in the directory contents so
       foreign stubs can depend on generated headers and similar files. *)
    List.filter_map libraries ~f:(fun dep ->
      match (dep : Lib_dep.t) with
      | Re_export _ | Direct _ | Instantiate _ -> None
      | Select s ->
        let ext = Path.Local.basename s.result_fn |> Filename.extension in
        (match Filename.Extension.Or_empty.extension ext with
         | None -> Some (Path.Local.to_string s.result_fn)
         | Some ext ->
           (match Dialect.DB.find_by_extension dialects ext with
            | Some _ -> None
            | None -> Some (Path.Local.to_string s.result_fn))))
  ;;

  let merge_copies maps =
    List.fold_left maps ~init:Path.Build.Map.empty ~f:(fun acc map ->
      Path.Build.Map.union acc map ~f:(fun _ a _ -> Some a))
  ;;

  (* As a side-effect, setup user rules and copy_files rules. *)
  let load_text_files sctx st_dir stanzas ~dir ~src_dir =
    let from_source = Source_tree.Dir.filenames st_dir in
    match stanzas with
    | [] -> Memo.return (from_source, Path.Build.Map.empty)
    | _ :: _ ->
      (* Interpret a few stanzas in order to determine the list of files generated
         by the user. *)
      let no_copies files = files, Path.Build.Map.empty in
      let+ generated_files, copies =
        let* expander = Super_context.expander sctx ~dir in
        Memo.parallel_map stanzas ~f:(fun stanza ->
          match Stanza.repr stanza with
          | Rocq_stanza.Rocqpp.T { modules; _ } ->
            Rocq_sources.mlg_files ~sctx ~dir ~modules
            >>| List.rev_map ~f:(fun mlg_file ->
              Path.Build.set_extension mlg_file ~ext:Filename.Extension.ml
              |> Path.Build.basename)
            >>| no_copies
          | Rocq_stanza.Extraction.T s ->
            Memo.return
              (Rocq_stanza.Extraction.target_fnames s
               |> List.map ~f:Filename.of_string_exn)
            >>| no_copies
          | Rule_conf.T rule ->
            Simple_rules.user_rule sctx rule ~dir ~expander ~find:(copy_origin sctx)
            >>| (function
             | None -> no_copies []
             | Some (targets, copies) ->
               (* CR-someday amokhov: Do not ignore directory targets. *)
               Filename.Set.to_list targets.files, copies)
          | Copy_files.T def ->
            Simple_rules.copy_files sctx def ~src_dir ~dir ~expander
            >>| fun (files, copies) -> Path.Set.to_list_map files ~f:Path.basename, copies
          | Generate_sites_module_stanza.T def ->
            Generate_sites_module_rules.setup_rules sctx ~dir def
            >>| fun fn -> no_copies [ Filename.of_string_exn fn ]
          | Library.T { buildable; _ }
          | Executables.T { buildable; _ }
          | Tests.T { exes = { buildable; _ }; _ } ->
            let dialects = Source_tree.Dir.project st_dir |> Dune_project.dialects in
            let select_deps_files = select_deps_files ~dialects buildable.libraries in
            let ctypes_files =
              (* Also manually add files generated by ctypes rules. *)
              Option.map buildable.ctypes ~f:Ctypes_field.generated_ml_and_c_files
              |> Option.value ~default:[]
            in
            Memo.return
              (List.map (select_deps_files @ ctypes_files) ~f:Filename.of_string_exn)
            >>| no_copies
          | _ -> Memo.return (no_copies []))
        >>| List.split
      in
      let generated_files = Filename.Array.Set.of_list (List.concat generated_files) in
      Filename.Array.Set.union generated_files from_source, merge_copies copies
  ;;

  module Key = struct
    module Super_context = Super_context.As_memo_key

    type t = Super_context.t * Path.Build.t

    let to_dyn (sctx, path) =
      Dyn.Tuple [ Super_context.to_dyn sctx; Path.Build.to_dyn path ]
    ;;

    let equal = Tuple.T2.equal Super_context.equal Path.Build.equal
    let hash = Tuple.T2.hash Super_context.hash Path.Build.hash
  end

  let lookup_vlib sctx ~current_dir ~loc ~dir ~for_ =
    match Path.Build.equal current_dir dir with
    | true ->
      User_error.raise
        ~loc
        [ Pp.text
            "Virtual library and its implementation(s) cannot be defined in the same \
             directory"
        ]
    | false -> Load.get sctx ~dir >>= ml ~for_
  ;;

  let human_readable_description dir =
    Pp.textf
      "Computing directory contents of %s"
      (Path.to_string_maybe_quoted (Path.build dir))
  ;;

  let mlds ~sctx ~dir ~dune_file ~files =
    Memo.lazy_ ~name:"documentation-sources" (fun () ->
      let* expander = Super_context.expander sctx ~dir in
      Doc_sources.build_mlds_map dune_file ~dir ~files expander)
  ;;

  let ml_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs ~for_ =
    Memo.lazy_ ~name:"ml-sources" (fun () ->
      let lookup_vlib = lookup_vlib sctx ~current_dir:dir ~for_ in
      let libs = Scope.DB.find_by_dir dir >>| Scope.libs in
      let* expander = Super_context.expander sctx ~dir
      and* dirs = Memo.Lazy.force dirs in
      Ml_sources.make
        ~expander
        ~libs
        ~for_
        ~project
        ~lib_config
        ~loc
        ~include_subdirs
        ~lookup_vlib
        dirs)
  ;;

  let language_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs =
    ( ml_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs ~for_:Ocaml
    , ml_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs ~for_:Melange
    )
  ;;

  let make_standalone sctx st_dir ~dir (d : Dune_file.t) =
    let human_readable_description () = human_readable_description dir in
    { Standalone_or_root.contents =
        Memo.lazy_ ~name:"standalone-dir-contents" ~human_readable_description (fun () ->
          let include_subdirs = Loc.none, Include_subdirs.No in
          let ctx = Super_context.context sctx in
          let lib_config =
            let+ ocaml = Context.ocaml ctx in
            ocaml.lib_config
          in
          let stanzas = Dune_file.stanzas d in
          let project = Dune_file.project d in
          let+ (files, copy_sources), rules =
            Rules.collect (fun () ->
              let src_dir = Dune_file.dir d in
              stanzas >>= load_text_files sctx st_dir ~src_dir ~dir)
          in
          let dirs =
            Memo.lazy_ ~name:"standalone-source-file-dirs" (fun () ->
              let+ stanzas = stanzas in
              Nonempty_list.
                [ { Source_file_dir.dir
                  ; path_to_root = []
                  ; files
                  ; source_dir = Some st_dir
                  ; stanzas
                  }
                ])
          in
          let loc = loc_of_dune_file st_dir in
          let ml, melange =
            language_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs
          in
          let mlds = mlds ~sctx ~dir ~dune_file:d ~files in
          { Standalone_or_root.root =
              { kind = Standalone
              ; source_dir = Some st_dir
              ; dir
              ; dir_renames = []
              ; text_files = files
              ; copy_sources
              ; ocaml = ml
              ; melange
              ; mlds
              ; foreign_sources =
                  Memo.lazy_ ~name:"standalone-foreign-sources" (fun () ->
                    let dune_version = Dune_project.dune_version project in
                    let* stanzas = stanzas
                    and* dirs = Memo.Lazy.force dirs in
                    Foreign_sources.make stanzas ~dir ~dune_version ~dirs)
              ; rocq =
                  Memo.lazy_ ~name:"standalone-rocq-sources" (fun () ->
                    let+ stanzas = stanzas
                    and+ dirs = Memo.Lazy.force dirs in
                    Rocq_sources.of_dir stanzas ~dir ~include_subdirs ~dirs)
              }
          ; rules
          ; subdirs = Path.Build.Map.empty
          })
    }
  ;;

  module Dir_renames : sig
    type t

    val empty : t

    val expand
      :  Super_context.t
      -> dir:Path.Build.t
      -> File_binding.Unexpanded.t list
      -> t Memo.t

    val translate : t -> Filename.t list -> Filename.t list
    val to_list : t -> (Filename.t list * Filename.t list) list
  end = struct
    type binding =
      { src : Filename.t list
      ; dst : Filename.t list
      }

    type t = binding list

    let empty : t = []

    let descendant_segments ~loc ~what path ~of_ =
      match Path.Local.descendant path ~of_ with
      | None ->
        User_error.raise
          ~loc
          [ Pp.textf
              "%s must be a descendant of the directory containing the (include_subdirs \
               ...) stanza."
              what
          ]
      | Some path ->
        (match Path.Local.explode path with
         | [] ->
           User_error.raise
             ~loc
             [ Pp.textf
                 "%s must not be the directory containing the (include_subdirs ...) \
                  stanza."
                 what
             ]
         | segments -> segments)
    ;;

    let expand_binding ~dir binding =
      match File_binding.Expanded.dst_with_loc binding with
      | None -> None
      | Some (dst_loc, dst) ->
        let root = Path.Build.local dir in
        let src =
          descendant_segments
            ~loc:(File_binding.Expanded.src_loc binding)
            ~what:"The source directory"
            (File_binding.Expanded.src binding |> Path.Build.local)
            ~of_:root
        in
        let dst =
          descendant_segments
            ~loc:dst_loc
            ~what:"The destination directory"
            (Path.Local.relative root dst)
            ~of_:root
        in
        if List.length src <> List.length dst
        then
          User_error.raise
            ~loc:dst_loc
            [ Pp.text
                "The source and destination directories must have the same number of \
                 path components."
            ]
        else Some (Path.Local.of_comps src, (dst_loc, { src; dst }))
    ;;

    let expand sctx ~dir dirs =
      let* expand =
        let+ expander = Super_context.expander sctx ~dir in
        Expander.expand_str expander
      in
      let+ bindings =
        Memo.parallel_map dirs ~f:(fun binding ->
          File_binding_expand.expand binding ~dir ~f:(fun sw ->
            Action_builder.evaluate_and_collect_facts (expand sw) >>| fst))
      in
      List.filter_map bindings ~f:(expand_binding ~dir)
      |> Path.Local.Map.of_list_reducei
           ~f:(fun src ((_, first) as previous) (loc, second) ->
             if List.equal Filename.equal first.dst second.dst
             then previous
             else
               User_error.raise
                 ~loc
                 [ Pp.textf
                     "The directory %s is mapped to both %s and %s."
                     (Path.Local.to_string_maybe_quoted src)
                     (Path.Local.of_comps first.dst |> Path.Local.to_string_maybe_quoted)
                     (Path.Local.of_comps second.dst |> Path.Local.to_string_maybe_quoted)
                 ])
      |> Path.Local.Map.values
      |> List.map ~f:snd
    ;;

    let rec drop_prefix path prefix =
      match path, prefix with
      | path, [] -> Some path
      | p :: path, prefix :: prefixes when Filename.equal p prefix ->
        drop_prefix path prefixes
      | [], _ :: _ | _ :: _, _ :: _ -> None
    ;;

    let translate (t : t) path =
      List.fold_left t ~init:None ~f:(fun best { src; dst } ->
        match drop_prefix path src with
        | None -> best
        | Some rest ->
          let src_len = List.length src in
          (match best with
           | None -> Some (src_len, dst, rest)
           | Some (best_len, _, _) when src_len > best_len -> Some (src_len, dst, rest)
           | Some _ -> best))
      |> function
      | None -> path
      | Some (_, dst, rest) -> dst @ rest
    ;;

    let to_list t = List.map t ~f:(fun { src; dst } -> src, dst)
  end

  let make_group_root
        sctx
        ~dir
        { Dir_status.Group_root.qualification; dune_file; source_dir; components }
    =
    let include_subdirs =
      let loc, qualif_mode = qualification in
      loc, Include_subdirs.Include qualif_mode
    in
    let+ dir_renames =
      match snd qualification with
      | Unqualified | Qualified { dirs = [] } -> Memo.return Dir_renames.empty
      | Qualified { dirs } -> Dir_renames.expand sctx ~dir dirs
    in
    let loc = loc_of_dune_file source_dir in
    let contents =
      Memo.lazy_
        ~name:"group-dir-contents"
        ~human_readable_description:(fun () -> human_readable_description dir)
        (fun () ->
           let ctx = Super_context.context sctx in
           let stanzas = Dune_file.stanzas dune_file in
           let project = Dune_file.project dune_file in
           let+ ((files, copies), subdirs), rules =
             Rules.collect (fun () ->
               Memo.fork_and_join
                 (fun () ->
                    stanzas
                    >>= load_text_files
                          sctx
                          source_dir
                          ~src_dir:(Dune_file.dir dune_file)
                          ~dir)
                 (fun () ->
                    let* components = components in
                    Memo.parallel_map
                      components
                      ~f:(fun { dir; path_to_group_root; source_dir; stanzas } ->
                        let path_to_root =
                          Dir_renames.translate dir_renames path_to_group_root
                        in
                        let+ files, copies =
                          load_text_files
                            sctx
                            source_dir
                            stanzas
                            ~src_dir:(Source_tree.Dir.path source_dir)
                            ~dir
                        in
                        ( copies
                        , { Source_file_dir.dir
                          ; path_to_root
                          ; files
                          ; source_dir = Some source_dir
                          ; stanzas
                          } ))))
           in
           let subdir_copies, subdirs = List.split subdirs in
           let copy_sources = merge_copies (copies :: subdir_copies) in
           let dirs =
             Memo.lazy_ ~name:"group-source-file-dirs" (fun () ->
               let+ stanzas = stanzas in
               Nonempty_list.(
                 { Source_file_dir.dir
                 ; path_to_root = []
                 ; files
                 ; source_dir = Some source_dir
                 ; stanzas
                 }
                 :: subdirs))
           in
           let lib_config =
             let+ ocaml = Context.ocaml ctx in
             ocaml.lib_config
           in
           let ml, melange =
             language_sources sctx ~dir ~project ~lib_config ~loc ~include_subdirs ~dirs
           in
           let foreign_sources =
             Memo.lazy_ ~name:"group-foreign-sources" (fun () ->
               let dune_version = Dune_project.dune_version project in
               let* stanzas = stanzas
               and* dirs = Memo.Lazy.force dirs in
               Foreign_sources.make stanzas ~dir ~dune_version ~dirs)
           in
           let rocq =
             Memo.lazy_ ~name:"group-rocq-sources" (fun () ->
               let+ stanzas = stanzas
               and+ dirs = Memo.Lazy.force dirs in
               Rocq_sources.of_dir stanzas ~dir ~dirs ~include_subdirs)
           in
           let mlds = mlds ~sctx ~dir ~dune_file ~files in
           let dir_renames = Dir_renames.to_list dir_renames in
           let subdirs =
             List.map
               subdirs
               ~f:
                 (fun
                   { Source_file_dir.dir
                   ; path_to_root = _
                   ; files
                   ; source_dir
                   ; stanzas = _
                   }
                 ->
                 { kind = Group_part
                 ; source_dir
                 ; dir
                 ; dir_renames
                 ; text_files = files
                 ; copy_sources
                 ; ocaml = ml
                 ; melange
                 ; foreign_sources
                 ; mlds
                 ; rocq
                 })
           in
           let root =
             { kind = Group_root subdirs
             ; source_dir = Some source_dir
             ; dir
             ; dir_renames
             ; text_files = files
             ; copy_sources
             ; ocaml = ml
             ; melange
             ; foreign_sources
             ; mlds
             ; rocq
             }
           in
           { Standalone_or_root.root
           ; rules
           ; subdirs = Path.Build.Map.of_list_map_exn subdirs ~f:(fun x -> x.dir, x)
           })
    in
    { Standalone_or_root.contents }
  ;;

  let get0_impl (sctx, dir) : triage Memo.t =
    Dir_status.DB.get ~dir
    >>= function
    | Is_component_of_a_group_but_not_the_root { group_root; stanzas = _ } ->
      Memo.return @@ Group_part group_root
    | Generated ->
      Memo.return @@ Standalone_or_root (Standalone_or_root.empty ~dir ~source_dir:None)
    | Lock_dir source_dir | Source_only source_dir ->
      Memo.return
      @@ Standalone_or_root (Standalone_or_root.empty ~dir ~source_dir:(Some source_dir))
    | Standalone (st_dir, d) ->
      Memo.return @@ Standalone_or_root (make_standalone sctx st_dir ~dir d)
    | Group_root root ->
      let+ group_root = make_group_root sctx root ~dir in
      Standalone_or_root group_root
  ;;

  let memo0 =
    Memo.create
      "dir-contents-get0"
      get0_impl
      ~input:(module Key)
      ~human_readable_description:(fun (_, dir) ->
        Pp.textf
          "Computing directory contents of %s"
          (Path.to_string_maybe_quoted (Path.build dir))
        |> Option.some)
  ;;

  let get sctx ~dir =
    Memo.exec memo0 (sctx, dir)
    >>= function
    | Standalone_or_root { contents } ->
      let+ { root; rules = _; subdirs = _ } = Memo.Lazy.force contents in
      root
    | Group_part group_root ->
      Memo.exec memo0 (sctx, group_root)
      >>= (function
       | Group_part _ -> assert false
       | Standalone_or_root { contents } ->
         let+ { root; rules = _; subdirs = _ } = Memo.Lazy.force contents in
         root)
  ;;

  let triage sctx ~dir = Memo.exec memo0 (sctx, dir)
end

include Load

let modules_of_local_lib sctx lib ~for_ =
  let info = Lib.Local.info lib in
  let dir = Lib_info.src_dir info in
  let* t = get sctx ~dir
  and* libs = Scope.DB.find_by_dir dir >>| Scope.libs in
  ml t ~for_
  >>= Ml_sources.modules
        ~libs
        ~for_:(Library (Lib_info.lib_id info |> Lib_id.to_local_exn))
;;

let modules_of_lib sctx lib ~for_ =
  match
    let info = Lib.info lib in
    Lib_info.modules info ~for_
  with
  | External modules -> Memo.return modules
  | Local ->
    let+ modules = modules_of_local_lib sctx (Lib.Local.of_lib_exn lib) ~for_ in
    Some (Modules.With_vlib.modules modules)
;;

let () =
  Fdecl.set Expander.lookup_artifacts (fun ~dir ~for_ ->
    let* t =
      Context.DB.by_dir dir >>| Context.name >>= Super_context.find_exn >>= Load.get ~dir
    in
    ml t ~for_ >>= Ml_sources.artifacts)
;;
