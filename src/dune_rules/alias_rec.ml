open Import
module Alias_status = Alias_builder.Alias_status

module Alias_build_info = struct
  type t =
    { alias_status : Alias_status.t
    ; allowed_build_only_subdirs : Filename.Set.t
    }

  let of_dir_set ~status dirs =
    let allowed_build_only_subdirs =
      match Dir_set.toplevel_subdirs dirs with
      | Infinite -> Filename.Set.empty
      | Finite sub_dirs -> sub_dirs
    in
    { alias_status = status; allowed_build_only_subdirs }
  ;;
end

let dep_on_alias_build_info_if_exists alias =
  let open Action_builder.O in
  Load_rules.load_build_dir ~dir:(Alias.dir alias)
  |> Action_builder.of_memo
  >>= function
  | Build { aliases; allowed_subdirs; rules_here = _ } ->
    (match Alias.Name.Map.find aliases (Alias.name alias) with
     | None ->
       Action_builder.return
         (Alias_build_info.of_dir_set ~status:Not_defined allowed_subdirs)
     | Some _ ->
       let deps = Dep.Set.singleton (Dep.alias alias) in
       let+ () = Build_system.record_deps deps in
       Alias_build_info.of_dir_set ~status:Defined allowed_subdirs)
  | Under_directory_target _ ->
    Action_builder.return (Alias_build_info.of_dir_set ~status:Not_defined Dir_set.empty)
;;

module In_melange_target_dir = struct
  let dep_on_alias_rec =
    let rec fold dir ~f =
      let open Action_builder.O in
      let* { Alias_build_info.alias_status; allowed_build_only_subdirs } = f dir in
      (* TODO there should be traversals that don't require this conversion *)
      Filename.Set.to_list allowed_build_only_subdirs
      |> Action_builder.List.map ~f:(fun s -> fold (Path.Build.relative_fname dir s) ~f)
      >>| List.fold_left ~init:alias_status ~f:Alias_status.combine
    in
    fun dir ~f -> fold dir ~f
  ;;
end

module Map_reduce = Source_tree.Dir.Make_map_reduce (Action_builder) (Alias_status)

let dep_on_alias_rec name dir =
  let open Action_builder.O in
  let dep_on_alias path = dep_on_alias_build_info_if_exists (Alias.make ~dir:path name) in
  let ctx_name, _ = Path.Build.extract_build_context_exn dir in
  let f =
    let build_dir =
      Context_name.build_dir (Context_name.of_string (Filename.to_string ctx_name))
    in
    fun dir ->
      let build_path =
        Path.Build.append_local build_dir (Source_tree.Dir.source_path dir)
      in
      let* { Alias_build_info.alias_status = found_in_source
           ; allowed_build_only_subdirs = _
           }
        =
        dep_on_alias build_path
      and* stanzas_in_dir =
        Action_builder.of_memo (Dune_file.stanzas_in_dir build_path)
      in
      match stanzas_in_dir with
      | None -> Action_builder.return found_in_source
      | Some stanzas ->
        let+ in_melange_target_dirs =
          let* melange_target_dirs =
            Dune_file.find_stanzas stanzas Melange_stanzas.Emit.key
            |> Action_builder.of_memo
            >>| List.map ~f:(fun mel ->
              Melange_stanzas.Emit.target_dir ~dir:build_path mel)
          in
          Action_builder.List.map
            melange_target_dirs
            ~f:(In_melange_target_dir.dep_on_alias_rec ~f:dep_on_alias)
        in
        List.fold_left
          in_melange_target_dirs
          ~init:found_in_source
          ~f:Alias_status.combine
  in
  Source_file_dir.source_tree_dir ~dir
  |> Action_builder.of_memo
  >>= function
  | None -> Action_builder.return Alias_status.Not_defined
  | Some src_dir ->
    Map_reduce.map_reduce
      src_dir
      ~traverse:Source_dir_status.Set.normal_only
      ~trace_event_name:"Alias builder"
      ~f
;;
