open Import
open Memo.O

type t =
  { project : Dune_project.t
  ; db : Lib.DB.t
  ; rocq_db : Rocq_lib.DB.t Memo.t
  ; root : Path.Build.t
  }

let root t = t.root
let project t = t.project
let libs t = t.db
let rocq_libs t = t.rocq_db

let raise_duplicate_library ~show_location ~previous_loc ~main_loc text =
  let compound = Compound_user_error.duplicate ~main_loc ~previous_loc text in
  let loc = Option.some_if show_location main_loc in
  User_error.raise
    ?loc
    ~compound
    [ text
    ; Pp.textf "- %s" (Loc.to_file_colon_line previous_loc)
    ; Pp.textf "- %s" (Loc.to_file_colon_line main_loc)
    ]
;;

let resolve_executable_deps
      t
      ~db
      ({ Executables.buildable; forbidden_libraries; _ } as exes)
  =
  let dune_version = Dune_project.dune_version t.project in
  let+ pps = Lib.DB.pps_for_preprocessing t.db buildable.preprocess.config in
  Lib.DB.resolve_user_written_deps
    db
    (Executables.exe_target exes)
    buildable.libraries
    ~allow_unused_libraries:buildable.allow_unused_libraries
    ~pps
    ~dune_version
    ~allow_overlaps:buildable.allow_overlapping_dependencies
    ~forbidden_libraries
;;

module DB = struct
  type scope = t
  type t = { by_dir : scope Path.Source.Map.t }

  let find_by_dir t dir = Find_closest_source_dir.find_by_dir_exn t.by_dir ~dir

  let find_by_project t project =
    Path.Source.Map.find_exn t.by_dir (Path.Source.of_local (Dune_project.root project))
  ;;

  module Found_or_redirect : sig
    type t = private
      | Found of Lib_info.external_
      | Redirect of
          { loc : Loc.t
          ; to_ : Lib_name.t
          ; enabled : Toggle.t Memo.t
          }
      | Deprecated_library_name of (Loc.t * Lib_name.t)

    val redirect
      :  enabled:Toggle.t Memo.t
      -> Lib_name.t
      -> Loc.t * Lib_name.t
      -> Lib_name.t * t

    val deprecated_library_name : Lib_name.t -> Loc.t * Lib_name.t -> Lib_name.t * t
    val found : Lib_info.external_ -> t
  end = struct
    type t =
      | Found of Lib_info.external_
      | Redirect of
          { loc : Loc.t
          ; to_ : Lib_name.t
          ; enabled : Toggle.t Memo.t
          }
      | Deprecated_library_name of (Loc.t * Lib_name.t)

    let redirect ~enabled from (loc, to_) =
      if Lib_name.equal from to_
      then Code_error.raise ~loc "Invalid redirect" [ "to_", Lib_name.to_dyn to_ ]
      else from, Redirect { loc; to_; enabled }
    ;;

    let deprecated_library_name from (loc, to_) =
      if Lib_name.equal from to_
      then Code_error.raise ~loc "Invalid redirect" [ "to_", Lib_name.to_dyn to_ ]
      else from, Deprecated_library_name (loc, to_)
    ;;

    let found x = Found x
  end

  module Library_related_stanza = struct
    type t =
      | Library of Library.t
      | Library_redirect of Library_redirect.Local.t
      | Deprecated_library_name of Deprecated_library_name.t
  end

  let create_db_from_stanzas =
    (* Here, [parent] is always the public_libs DB. Check the call to
       [create_db_from_stanzas] below. *)
    let resolve_found_or_redirect ~public_libs fr =
      match (fr : Found_or_redirect.t) with
      | Redirect { loc; to_; enabled; _ } ->
        let+ enabled =
          let+ toggle = enabled in
          Toggle.enabled toggle
        in
        if enabled
        then Lib.DB.Resolve_result.redirect_in_the_same_db (loc, to_)
        else Lib.DB.Resolve_result.not_found
      | Found lib -> Memo.return (Lib.DB.Resolve_result.found lib)
      | Deprecated_library_name lib ->
        Memo.return (Lib.DB.Resolve_result.redirect_by_name public_libs lib)
    in
    let resolve_lib_id ~public_libs lib_id_map lib_id =
      match Lib_id.Map.find lib_id_map lib_id with
      | None -> Memo.return Lib.DB.Resolve_result.not_found
      | Some found_or_redirect -> resolve_found_or_redirect ~public_libs found_or_redirect
    in
    fun ~instrument_with ~public_libs ~lib_config stanzas ->
      let by_name, by_id, _ =
        List.fold_left
          stanzas
          ~init:(Lib_name.Map.empty, Lib_id.Map.empty, Lib_name.Map.empty)
          ~f:(fun (by_name, by_id, libname_conflict_map) (dir, stanza) ->
            let lib_id, name, r2 =
              let src_dir = Path.drop_optional_build_context_src_exn (Path.build dir) in
              match (stanza : Library_related_stanza.t) with
              | Library_redirect s ->
                let lib_name, redirect =
                  let old_public_name = Lib_name.of_local s.old_name.lib_name in
                  let enabled =
                    Memo.lazy_ ~name:"library-redirect-enabled" (fun () ->
                      let* expander = Expander0.get ~dir in
                      Expander0.eval_blang expander s.old_name.enabled >>| Toggle.of_bool)
                    |> Memo.Lazy.force
                  in
                  Found_or_redirect.redirect ~enabled old_public_name s.new_public_name
                and lib_id = Library_redirect.Local.to_lib_id ~src_dir s in
                Some lib_id, lib_name, redirect
              | Deprecated_library_name s ->
                let lib_name, deprecated_lib =
                  let old_public_name = Deprecated_library_name.old_public_name s in
                  Found_or_redirect.deprecated_library_name
                    old_public_name
                    s.new_public_name
                in
                None, lib_name, deprecated_lib
              | Library (conf : Library.t) ->
                let info =
                  let expander = Expander0.get ~dir in
                  Library.to_lib_info conf ~expander ~dir ~lib_config |> Lib_info.of_local
                and lib_id = Library.to_lib_id ~src_dir conf in
                Some lib_id, Library.best_name conf, Found_or_redirect.found info
            in
            let libname_conflict_map =
              Lib_name.Map.update libname_conflict_map name ~f:(function
                | None -> Some r2
                | Some (r1 : Found_or_redirect.t) ->
                  let res =
                    match r1, r2 with
                    | Found _, Found _
                    | Found _, Redirect _
                    | Redirect _, Found _
                    | Redirect _, Redirect _ -> Ok r1
                    | Found info, Deprecated_library_name (loc, _)
                    | Deprecated_library_name (loc, _), Found info ->
                      Error (loc, Lib_info.loc info)
                    | ( Deprecated_library_name (loc2, lib2)
                      , Redirect { loc = loc1; to_ = lib1; _ } )
                    | ( Redirect { loc = loc1; to_ = lib1; _ }
                      , Deprecated_library_name (loc2, lib2) )
                    | ( Deprecated_library_name (loc1, lib1)
                      , Deprecated_library_name (loc2, lib2) ) ->
                      if Lib_name.equal lib1 lib2 then Ok r1 else Error (loc1, loc2)
                  in
                  (match res with
                   | Ok x -> Some x
                   | Error (loc1, loc2) ->
                     let main_message =
                       Pp.textf "Library %s is defined twice:" (Lib_name.to_string name)
                     in
                     raise_duplicate_library
                       ~show_location:false
                       ~main_loc:loc2
                       ~previous_loc:loc1
                       main_message))
            in
            let by_name =
              Lib_name.Map.update by_name name ~f:(function
                | None -> Some [ r2 ]
                | Some rest -> Some (r2 :: rest))
            and by_id =
              match lib_id with
              | None -> by_id
              | Some lib_id -> Lib_id.Map.add_exn by_id (Local lib_id) r2
            in
            by_name, by_id, libname_conflict_map)
      in
      let resolve name =
        match Lib_name.Map.find by_name name with
        | None | Some [] -> Memo.return []
        | Some [ fr ] -> resolve_found_or_redirect ~public_libs fr >>| List.singleton
        | Some frs -> Memo.parallel_map frs ~f:(resolve_found_or_redirect ~public_libs)
      and resolve_lib_id = resolve_lib_id ~public_libs by_id in
      Lib.DB.create
        ()
        ~parent:(Some public_libs)
        ~resolve
        ~resolve_lib_id
        ~all:(fun () -> Lib_name.Map.keys by_name |> Memo.return)
        ~instrument_with
  ;;

  type redirect_to =
    | Project of
        { project : Dune_project.t
        ; lib_id : Lib_id.Local.t
        ; enabled : Toggle.t Memo.t
        }
    | Name of (Loc.t * Lib_name.t)

  (* Create a database from the public libraries defined in the stanzas *)
  let public_libs =
    let resolve_redirect_to t rt =
      match rt with
      | Project { project; lib_id; enabled } ->
        let+ enabled =
          let+ toggle = enabled in
          Toggle.enabled toggle
        in
        if enabled
        then (
          let scope = find_by_project (Fdecl.get t) project in
          Lib.DB.Resolve_result.redirect_by_id scope.db (Local lib_id))
        else Lib.DB.Resolve_result.not_found
      | Name name -> Memo.return (Lib.DB.Resolve_result.redirect_in_the_same_db name)
    in
    let resolve_lib_id t public_libs lib_id =
      match Lib_id.Map.find public_libs lib_id with
      | None -> Memo.return Lib.DB.Resolve_result.not_found
      | Some rt -> resolve_redirect_to t rt
    in
    fun t ~instrument_with ~installed_libs stanzas ->
      let by_name, by_id =
        List.fold_left
          stanzas
          ~init:(Lib_name.Map.empty, Lib_id.Map.empty)
          ~f:
            (fun
              (by_name, by_id)
              ((dir, stanza) : Path.Build.t * Library_related_stanza.t)
            ->
            let candidate =
              match stanza with
              | Library ({ project; visibility = Public p; _ } as conf) ->
                let lib_id =
                  let src_dir =
                    Path.drop_optional_build_context_src_exn (Path.build dir)
                  in
                  Library.to_lib_id ~src_dir conf
                in
                let enabled =
                  Memo.lazy_ ~name:"library-enabled" (fun () ->
                    let* expander = Expander0.get ~dir in
                    Expander0.eval_blang expander conf.enabled_if >>| Toggle.of_bool)
                  |> Memo.Lazy.force
                in
                Some (Public_lib.name p, Project { project; lib_id; enabled }, Some lib_id)
              | Library _ | Library_redirect _ -> None
              | Deprecated_library_name s ->
                Some
                  (Deprecated_library_name.old_public_name s, Name s.new_public_name, None)
            in
            match candidate with
            | None -> by_name, by_id
            | Some (public_name, r2, lib_id2) ->
              let by_name =
                Lib_name.Map.update by_name public_name ~f:(function
                  | None -> Some [ r2 ]
                  | Some r1 -> Some (r2 :: r1))
              in
              let by_id =
                match lib_id2 with
                | None -> by_id
                | Some lib_id2 -> Lib_id.Map.add_exn by_id (Local lib_id2) r2
              in
              by_name, by_id)
      in
      let resolve_lib_id lib_id = resolve_lib_id t by_id lib_id in
      let resolve name =
        match Lib_name.Map.find by_name name with
        | None -> Memo.return []
        | Some rt -> Memo.List.map ~f:(resolve_redirect_to t) rt
      in
      let public_libs_db = Fdecl.create Dyn.opaque in
      let installed_libs =
        match installed_libs with
        | `Installed installed_libs -> installed_libs
        | `With_workspace_fallback (findlib, has_bigarray_library) ->
          let resolve_findlib = Lib.DB.resolve_in_findlib findlib ~has_bigarray_library in
          let resolve_workspace name =
            match Lib_name.Map.find by_name name with
            | None -> Memo.return []
            | Some rt ->
              Memo.List.map rt ~f:(function
                | Project _ as rt -> resolve_redirect_to t rt
                | Name name ->
                  Memo.return
                    (Lib.DB.Resolve_result.redirect_by_name
                       (Fdecl.get public_libs_db)
                       name))
          in
          Lib.DB.create
            ~parent:None
            ~resolve:(fun name ->
              resolve_findlib name
              >>= function
              | Some res -> Memo.return [ res ]
              | None -> resolve_workspace name)
            ~resolve_lib_id:(fun lib_id ->
              match (lib_id : Lib_id.t) with
              | Local _ -> Memo.return Lib.DB.Resolve_result.not_found
              | External _ ->
                resolve_findlib (Lib_id.name lib_id)
                >>| Option.value ~default:Lib.DB.Resolve_result.not_found)
            ~instrument_with
            ~all:(fun () ->
              Findlib.all_packages findlib >>| List.map ~f:Dune_package.Entry.name)
            ()
      in
      let db =
        Lib.DB.create
          ~parent:(Some installed_libs)
          ~resolve
          ~resolve_lib_id
          ~instrument_with
          ~all:(fun () -> Lib_name.Map.keys by_name |> Memo.return)
          ()
      in
      Fdecl.set public_libs_db db;
      db
  ;;

  let scopes_by_dir
        ~build_dir
        ~lib_config
        ~projects_by_root
        ~public_libs
        ~instrument_with
        context
        stanzas
        rocq_stanzas
    =
    let stanzas_by_project_dir =
      List.map stanzas ~f:(fun (dir, stanza) ->
        let project =
          match (stanza : Library_related_stanza.t) with
          | Library lib -> lib.project
          | Library_redirect x -> x.project
          | Deprecated_library_name x -> x.project
        in
        Path.Source.of_local (Dune_project.root project), (dir, stanza))
      |> Path.Source.Map.of_list_multi
    in
    let db_by_project_dir =
      Path.Source.Map.merge
        projects_by_root
        stanzas_by_project_dir
        ~f:(fun _dir project stanzas ->
          let project = Option.value_exn project in
          let stanzas = Option.value stanzas ~default:[] in
          Some (project, stanzas))
      |> Path.Source.Map.map ~f:(fun (project, stanzas) ->
        let db =
          create_db_from_stanzas stanzas ~instrument_with ~public_libs ~lib_config
        in
        project, db)
    in
    let rocq_scopes =
      Rocq_scope.make
        context
        ~public_libs
        rocq_stanzas
        ~db_by_project_dir
        ~projects_by_root
    in
    Path.Source.Map.mapi db_by_project_dir ~f:(fun dir (project, db) ->
      let root = Path.Build.append_local build_dir (Dune_project.root project) in
      let rocq_db = Rocq_scope.find rocq_scopes ~dir in
      { project; db; rocq_db; root })
  ;;

  let create ~context ~projects_by_root stanzas rocq_stanzas =
    let t = Fdecl.create Dyn.opaque in
    let context_name = context in
    let* context = Context.DB.get context in
    let build_dir = Context.build_dir context in
    let* ocaml = Context.ocaml context in
    let lib_config = ocaml.lib_config in
    let instrument_with = Context.instrument_with context in
    let+ public_libs =
      let+ installed_libs =
        let* use_workspace_fallback =
          match Context.kind context with
          | Default | Opam _ -> Memo.return false
          | Lock ->
            Lock_dir.get context_name
            >>| (function
             | Ok lock_dir -> not (Dune_pkg.Lock_dir.self_contained lock_dir)
             | Error _ -> false)
        in
        match use_workspace_fallback with
        | false -> Lib.DB.installed context >>| fun db -> `Installed db
        | true ->
          let+ findlib = Findlib.create context_name in
          `With_workspace_fallback
            (findlib, Ocaml.Version.has_bigarray_library ocaml.version)
      in
      public_libs t ~instrument_with ~installed_libs stanzas
    in
    let by_dir =
      scopes_by_dir
        ~build_dir
        ~lib_config
        ~projects_by_root
        ~public_libs
        ~instrument_with
        context
        stanzas
        rocq_stanzas
    in
    let value = { by_dir } in
    Fdecl.set t value;
    value, public_libs
  ;;

  let create_from_stanzas ~projects_by_root ~(context : Context_name.t) stanzas =
    let stanzas, rocq_stanzas =
      let build_dir = Context_name.build_dir context in
      Dune_file.fold_static_stanzas
        stanzas
        ~init:([], [])
        ~f:(fun dune_file stanza (acc, rocq_acc) ->
          match Stanza.repr stanza with
          | Library.T lib ->
            let ctx_dir = Path.Build.append_source build_dir (Dune_file.dir dune_file) in
            (ctx_dir, Library_related_stanza.Library lib) :: acc, rocq_acc
          | Deprecated_library_name.T d ->
            let ctx_dir = Path.Build.append_source build_dir (Dune_file.dir dune_file) in
            (ctx_dir, Deprecated_library_name d) :: acc, rocq_acc
          | Library_redirect.Local.T d ->
            let ctx_dir = Path.Build.append_source build_dir (Dune_file.dir dune_file) in
            (ctx_dir, Library_redirect d) :: acc, rocq_acc
          | Rocq_stanza.Theory.T rocq_lib ->
            let ctx_dir = Path.Build.append_source build_dir (Dune_file.dir dune_file) in
            acc, (ctx_dir, rocq_lib) :: rocq_acc
          | _ -> acc, rocq_acc)
    in
    create ~projects_by_root ~context stanzas rocq_stanzas
  ;;

  let all =
    Per_context.create_by_name ~name:"scope" (fun context ->
      Memo.Lazy.create ~name:"scope" (fun () ->
        let* projects_by_root = Dune_load.projects_by_root ()
        and* stanzas = Dune_load.dune_files context in
        create_from_stanzas ~projects_by_root ~context stanzas)
      |> Memo.Lazy.force)
    |> Staged.unstage
  ;;

  let create_from_stanzas (context : Context_name.t) = all context

  let with_all context ~f =
    let+ scopes, _ = create_from_stanzas (Context.name context) in
    let find = find_by_project scopes in
    f find
  ;;

  let public_libs context =
    let+ _, public_libs = create_from_stanzas context in
    public_libs
  ;;

  let find_by_dir dir =
    let* context = Context.DB.by_dir dir in
    let+ scopes, _ = create_from_stanzas (Context.name context) in
    find_by_dir scopes dir
  ;;

  let find_by_project_root context project_root =
    let dir =
      match project_root with
      | None -> Context.build_dir context
      | Some project_root ->
        let build_context = Context.build_context context in
        Path.Build.append_local build_context.build_dir project_root
    in
    find_by_dir dir
  ;;

  let find_by_project context project =
    let+ scopes, _ = create_from_stanzas context in
    find_by_project scopes project
  ;;

  module Lib_entry = struct
    type t =
      | Library of Lib.Local.t
      | Deprecated_library_name of Deprecated_library_name.t

    let name = function
      | Library lib -> Lib.Local.to_lib lib |> Lib.name
      | Deprecated_library_name { old_name = old_public_name, _; _ } ->
        Public_lib.name old_public_name
    ;;

    let loc = function
      | Library lib -> Lib.Local.info lib |> Lib_info.loc
      | Deprecated_library_name { old_name = old_public_name, _; _ } ->
        Public_lib.loc old_public_name
    ;;

    module Set = struct
      type t =
        { libraries : Lib.Local.t list
        ; deprecated_library_names : Deprecated_library_name.t list
        }

      let empty = { libraries = []; deprecated_library_names = [] }

      let of_list =
        let by_name x = Lib.Local.info x |> Lib_info.name in
        fun xs ->
          let libraries, deprecated_library_names =
            List.partition_map xs ~f:(function
              | Library l -> Either.Left l
              | Deprecated_library_name l -> Either.Right l)
          in
          { libraries =
              List.sort libraries ~compare:(fun x y ->
                Lib_name.compare (by_name x) (by_name y))
          ; deprecated_library_names =
              List.sort
                deprecated_library_names
                ~compare:(fun { old_name = old_public_name, _; _ } y ->
                  Lib_name.compare
                    (Public_lib.name old_public_name)
                    (Public_lib.name (fst y.old_name)))
          }
      ;;

      let fold { libraries; deprecated_library_names } ~init ~f =
        let init =
          List.fold_left ~init libraries ~f:(fun acc lib -> f (Library lib) acc)
        in
        List.fold_left deprecated_library_names ~init ~f:(fun acc dep ->
          f (Deprecated_library_name dep) acc)
      ;;

      let partition_map t ~f =
        let l, r =
          fold t ~init:([], []) ~f:(fun x (l, r) ->
            match f x with
            | Either.Left x -> x :: l, r
            | Either.Right x -> l, x :: r)
        in
        List.(rev l, rev r)
      ;;
    end
  end

  let lib_entries_of_package =
    let stanzas_by_package =
      Per_context.create_by_name ~name:"scope-db-lib-stanzas" (fun ctx ->
        Memo.lazy_ ~name:"scope-db-lib-stanzas" (fun () ->
          let+ stanzas = Dune_load.dune_files ctx in
          Dune_file.fold_static_stanzas
            stanzas
            ~init:Package.Name.Map.empty
            ~f:(fun d stanza acc ->
              match Stanza.repr stanza with
              | Library.T lib ->
                (match lib.visibility with
                 | Private None -> acc
                 | Private (Some package) ->
                   Package.Name.Map.Multi.cons
                     acc
                     (Package.name package)
                     (`Private_library (Dune_file.dir d, lib))
                 | Public public ->
                   Package.Name.Map.Multi.cons
                     acc
                     (Package.name (Public_lib.package public))
                     (`Public_library (Dune_file.dir d, lib)))
              | Deprecated_library_name.T ({ old_name = old_public_name, _; _ } as d) ->
                let package = Public_lib.package old_public_name in
                Package.Name.Map.Multi.cons
                  acc
                  (Package.name package)
                  (`Deprecated_library_name d)
              | _ -> acc))
        |> Memo.Lazy.force)
      |> Staged.unstage
    in
    let resolve_lib build_dir db src_dir (lib : Library.t) =
      let lib_dir = Path.Build.append_source build_dir src_dir in
      let* enabled =
        let* expander = Expander0.get ~dir:lib_dir in
        Expander0.eval_blang expander lib.enabled_if
      in
      if not enabled
      then Memo.return None
      else
        Lib.DB.find_lib_id db (Local (Library.to_lib_id ~src_dir lib))
        >>| Option.map ~f:(fun lib -> Lib_entry.Library (Lib.Local.of_lib_exn lib))
    in
    let per_package =
      Memo.create
        "scope-db-lib-entries-of-package"
        ~input:
          (module struct
            type t = Context_name.t * Package.Name.t

            let equal = Tuple.T2.equal Context_name.equal Package.Name.equal
            let hash = Tuple.T2.hash Context_name.hash Package.Name.hash
            let to_dyn = Tuple.T2.to_dyn Context_name.to_dyn Package.Name.to_dyn
          end)
        (fun (ctx, pkg_name) ->
           let* by_pkg = stanzas_by_package ctx in
           match Package.Name.Map.find by_pkg pkg_name with
           | None -> Memo.return Lib_entry.Set.empty
           | Some stanzas ->
             let build_dir = Context_name.build_dir ctx in
             let* public_libs = public_libs ctx in
             let+ libs =
               Memo.parallel_map stanzas ~f:(function
                 | `Deprecated_library_name d ->
                   Memo.return (Some (Lib_entry.Deprecated_library_name d))
                 | `Public_library (src_dir, lib) ->
                   resolve_lib build_dir public_libs src_dir lib
                 | `Private_library (src_dir, lib) ->
                   let lib_dir = Path.Build.append_source build_dir src_dir in
                   let* db = find_by_dir lib_dir >>| libs in
                   resolve_lib build_dir db src_dir lib)
             in
             let libs = List.filter_opt libs |> Lib_entry.Set.of_list in
             let _by_name =
               Lib_entry.Set.fold libs ~init:Lib_name.Map.empty ~f:(fun entry2 by_name ->
                 let public_name = Lib_entry.name entry2 in
                 Lib_name.Map.update by_name public_name ~f:(function
                   | None -> Some entry2
                   | Some entry1 ->
                     let loc1 = Lib_entry.loc entry1
                     and loc2 = Lib_entry.loc entry2 in
                     let main_message =
                       Pp.textf
                         "Public library %s is defined twice:"
                         (Lib_name.to_string public_name)
                     in
                     raise_duplicate_library
                       ~show_location:true
                       ~main_loc:loc2
                       ~previous_loc:loc1
                       main_message))
             in
             libs)
    in
    fun ctx pkg_name -> Memo.exec per_package (ctx, pkg_name)
  ;;
end
