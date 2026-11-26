open Import

module Key : sig
  val encode : Package.Name.Set.t -> string
  val decode : string -> Package.Name.Set.t option
end = struct
  let reverse_table : (Digest.t, Package.Name.Set.t) Table.t =
    Table.create (module Digest) 128
  ;;

  let encode packages =
    let sorted = Package.Name.Set.to_list packages in
    let y = Digest.repr Repr.(list Package.Name.repr) sorted in
    (match Table.find reverse_table y with
     | None -> Table.set reverse_table y packages
     | Some packages' ->
       if not (Package.Name.Set.equal packages packages')
       then
         Code_error.raise
           "Hash collision between sets of packages"
           [ "cached", Package.Name.Set.to_dyn packages'
           ; "new", Package.Name.Set.to_dyn packages
           ]);
    Digest.to_string y
  ;;

  let decode s =
    match Digest.from_hex s with
    | None -> None
    | Some digest -> Table.find reverse_table digest
  ;;
end

let entry_resolver_fdecl
  : (Context_name.t
     -> Package.Name.t
     -> (Path.t Install.Entry.Expanded.t list * Package.Name.Set.t Memo.t) Memo.t)
      Fdecl.t
  =
  Fdecl.create Dyn.opaque
;;

let set_entry_resolver f = Fdecl.set entry_resolver_fdecl f

let dir ~context ~key =
  Path.Build.L.relative
    Private_context.t.build_dir
    [ Context_name.to_string context; ".packages"; key ]
;;

(* Key the package set's install entries by their materialised paths under
   the layout root. Packages install to the same destination only in
   sections without a per-package subdirectory, such as bin, man or the
   lib_root, share_root and libexec_root sections. As on a PATH listing a
   package before its dependencies, the provider depending on all the other
   providers of a destination wins. Without one, two of the providers do
   not depend on each other, and the collision is a user error naming
   them. *)
let compute_entries context_name root packages =
  let open Memo.O in
  let get_entries = Fdecl.get entry_resolver_fdecl in
  let* entries =
    Package.Name.Set.to_list packages
    |> Memo.parallel_map ~f:(fun pkg ->
      let install_paths =
        let roots = Install.Roots.opam_from_prefix Path.root ~relative:Path.relative in
        Install.Paths.make ~relative:Path.relative ~package:pkg ~roots
      in
      let+ entries, closure = get_entries context_name pkg in
      List.map entries ~f:(fun entry ->
        let relative =
          Install.Entry.relative_installed_path entry ~paths:install_paths
          |> Path.as_in_source_tree_exn
        in
        let dst = Path.Build.append_source root relative in
        dst, (pkg, closure, entry)))
  in
  List.concat entries
  |> Path.Build.Map.of_list_multi
  |> Path.Build.Map.to_list
  |> Memo.parallel_map ~f:(fun (dst, providers) ->
    match providers with
    | [ (pkg, _, entry) ] -> Memo.return (dst, (pkg, entry))
    | _ ->
      let+ providers =
        Memo.parallel_map providers ~f:(fun (pkg, closure, entry) ->
          let+ closure = closure in
          pkg, closure, entry)
      in
      let depends (pkg, closure, _) (other, _, _) =
        (not (Package.Name.equal pkg other)) && Package.Name.Set.mem closure other
      in
      let rec others before = function
        | [] -> []
        | a :: after -> (a, List.rev_append before after) :: others (a :: before) after
      in
      let providers = others [] providers in
      (match
         List.filter providers ~f:(fun (a, rest) ->
           List.for_all rest ~f:(fun b -> depends a b))
       with
       | [ ((pkg, _, entry), _) ] -> dst, (pkg, entry)
       | _ ->
         (match
            List.find_map providers ~f:(fun (a, rest) ->
              List.find rest ~f:(fun b -> (not (depends a b)) && not (depends b a))
              |> Option.map ~f:(fun b -> a, b))
          with
          | None ->
            Code_error.raise
              "Install_layout: providers depending on each other"
              [ "destination", Path.Build.to_dyn dst ]
          | Some ((pkg_a, _, (entry : _ Install.Entry.Expanded.t)), (pkg_b, _, _)) ->
            User_error.raise
              ~hints:[ Pp.text "Rename one of the install entries." ]
              [ Pp.textf
                  "%S and %S both install %S to section %s."
                  (Package.Name.to_string pkg_a)
                  (Package.Name.to_string pkg_b)
                  (Install.Entry.Dst.to_string entry.dst)
                  (Section.to_string entry.section)
              ; Pp.text
                  "Neither package depends on the other, so neither takes precedence, \
                   and this section has no per-package subdirectory to keep their files \
                   apart."
              ])))
  >>| Path.Build.Map.of_list_exn
;;

let entries =
  let rocq_deps entries =
    let dirs, deps =
      Path.Build.Map.foldi
        entries
        ~init:(Path.Build.Map.empty, Dep.Set.empty)
        ~f:(fun dst (_, (entry : Path.t Install.Entry.Expanded.t)) (dirs, deps) ->
          let is_lib_entry =
            match (entry.section : Section.t) with
            | Lib | Libexec -> true
            | _ -> false
          in
          match (entry.kind : Install.Entry.Expanded.kind) with
          | Directory ->
            let deps =
              if is_lib_entry then Dep.Set.add deps (Dep.file (Path.build dst)) else deps
            in
            dirs, deps
          | File ->
            let dir = Path.Build.parent_exn dst in
            let dirs =
              Path.Build.Map.update dirs dir ~f:(fun contents ->
                let paths, has_other_entries =
                  Option.value contents ~default:([], false)
                in
                if is_lib_entry
                then Some (dst :: paths, has_other_entries)
                else Some (paths, true))
            in
            dirs, deps)
    in
    Path.Build.Map.foldi dirs ~init:deps ~f:(fun dir (paths, has_other_entries) deps ->
      match paths with
      | [] -> deps
      | _ ->
        (* Literal-name selectors scan their list for every generated file. *)
        if has_other_entries
        then
          List.fold_left paths ~init:deps ~f:(fun deps dst ->
            Dep.Set.add deps (Dep.file (Path.build dst)))
        else
          File_selector.of_predicate_lang
            ~dir:(Path.build dir)
            ~only_generated_files:true
            Predicate_lang.true_
          |> Dep.file_selector
          |> Dep.Set.add deps)
  in
  let set_hash s = List.hash Package.Name.hash (Package.Name.Set.to_list s) in
  let memo =
    Memo.create
      "install-layout-entries"
      ~input:
        (module struct
          type t = Context_name.t * Package.Name.Set.t

          let equal = Tuple.T2.equal Context_name.equal Package.Name.Set.equal
          let hash = Tuple.T2.hash Context_name.hash set_hash
          let to_dyn = Tuple.T2.to_dyn Context_name.to_dyn Package.Name.Set.to_dyn
        end)
      (fun (context, packages) ->
         let key = Key.encode packages in
         let root = dir ~context ~key in
         let open Memo.O in
         let+ entries = compute_entries context root packages in
         entries, lazy (rocq_deps entries))
  in
  fun context packages -> Memo.exec memo (context, packages)
;;

let deps context_name packages =
  let open Action_builder.O in
  let* entries, _ = Action_builder.of_memo (entries context_name packages) in
  let files =
    Path.Build.Map.to_list entries
    |> List.map ~f:(fun (dst, (package, (entry : _ Install.Entry.Expanded.t))) ->
      package, (entry.section, Path.build dst))
  in
  let+ () = Action_builder.paths (List.map files ~f:(fun (_, (_, path)) -> path)) in
  Package.Name.Map.of_list_multi files
  |> Package.Name.Map.map ~f:Section.Map.of_list_multi
;;

let root context_name packages = dir ~context:context_name ~key:(Key.encode packages)

let bin_dir context_name packages =
  let open Action_builder.O in
  let* entries, _ = Action_builder.of_memo (entries context_name packages) in
  let+ () =
    Path.Build.Map.foldi
      entries
      ~init:[]
      ~f:(fun dst (_, (entry : _ Install.Entry.Expanded.t)) bins ->
        match entry.section with
        | Bin -> Path.build dst :: bins
        | _ -> bins)
    |> Action_builder.paths
  in
  let { Install.Roots.bin; _ } =
    Install.Roots.opam_from_prefix
      (root context_name packages)
      ~relative:Path.Build.relative
  in
  bin
;;

let make_dispatch ~dir ~directory_targets subdirs f =
  let rules = Rules.collect_unit f in
  Build_config.Gen_rules.make
    ~build_dir_only_sub_dirs:
      (Build_config.Gen_rules.Build_only_sub_dirs.singleton ~dir subdirs)
    ~directory_targets
    rules
;;

let gen_rules context_name ~dir rest =
  let open Memo.O in
  match rest with
  | [] ->
    Memo.return
    @@ make_dispatch
         ~dir
         ~directory_targets:Path.Build.Map.empty
         Subdir_set.all
         (fun () -> Memo.return ())
  | [ key ] ->
    (match Key.decode key with
     | None -> Memo.return Build_config.Gen_rules.no_rules
     | Some packages ->
       let+ entries, _ = entries context_name packages in
       let directory_targets =
         Path.Build.Map.filter_map entries ~f:(fun (_, entry) ->
           match (entry.kind : Install.Entry.Expanded.kind) with
           | File -> None
           | Directory -> Some Loc.none)
       in
       make_dispatch ~dir ~directory_targets Subdir_set.empty (fun () ->
         Path.Build.Map.to_seq entries
         |> Memo.parallel_iter_seq ~f:(fun (dst, (_, { Install.Entry.kind; src; _ })) ->
           let { Action_builder.With_targets.build; targets } =
             match (kind : Install.Entry.Expanded.kind) with
             | File -> Action_builder.symlink ~src ~dst
             | Directory -> Action_builder.symlink_dir ~src ~dst
           in
           Rules.Produce.rule (Rule.make ~info:(Rule.Info.of_loc_opt None) ~targets build))))
  | _ :: _ :: _ ->
    Memo.return
    @@ Build_config.Gen_rules.Redirect_to_parent Build_config.Gen_rules.Rules.empty
;;

module For_rocq_only = struct
  (* Rocq puts the layout's [lib] dir on [OCAMLPATH], where findlib walks
     eagerly. For a race-free, deterministic walk, every entry findlib could
     see must be a declared dep. In the opam layout, both {!Section.Lib} and
     {!Section.Libexec} are under [lib/<package>]; Dune uses Libexec for native
     OCaml plugins so that their executable bit is preserved. Bulk {!env}
     doesn't work: it also pulls in {!Section.Lib_root} entries, which include
     Rocq theory [.vo] files under
     [lib/coq/user-contrib/...]; in the same-package theory-plus-plugin case,
     that creates a build cycle (the theory rule depending on its own output
     via the layout symlink). Filtering to {!Section.Lib} and
     {!Section.Libexec} excludes root-section content (theory output) while
     keeping METAs, .cmi, .cmxs etc. — all upstream of theory compilation. *)
  let lib_root context_name packages =
    let open Action_builder.O in
    let+ () =
      if Package.Name.Set.is_empty packages
      then Action_builder.return ()
      else
        let* _, deps = Action_builder.of_memo (entries context_name packages) in
        Action_builder.deps (Lazy.force deps)
    in
    let layout_root = root context_name packages in
    let { Install.Roots.lib_root; _ } =
      Install.Roots.opam_from_prefix layout_root ~relative:Path.Build.relative
    in
    lib_root
  ;;
end
