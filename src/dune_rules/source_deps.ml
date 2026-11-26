open Import
open Memo.O

module Map_reduce =
  Source_tree.Dir.Make_map_reduce
    (Memo)
    (Monoid.Product (Monoid.Union (Path.Set)) (Monoid.Union (Path.Set)))

let files_with_filter dir ~filter =
  let prefix_with, dir =
    match (dir : Path.t) with
    | In_source_tree dir -> Path.root, Source_tree.find_dir dir
    | otherwise ->
      let prefix_with, _ = Path.extract_build_context_dir_exn otherwise in
      ( prefix_with
      , Source_file_dir.source_tree_dir ~dir:(Path.as_in_build_dir_exn otherwise) )
  in
  dir
  >>= function
  | None -> Memo.return (Dep.Set.empty, Path.Set.empty)
  | Some dir ->
    let+ files, empty_directories =
      Map_reduce.map_reduce
        dir
        ~traverse:Source_dir_status.Set.all
        ~trace_event_name:"Source deps"
        ~f:(fun dir ->
          let path = Path.append_local prefix_with @@ Source_tree.Dir.source_path dir in
          let files =
            Source_tree.Dir.filenames dir
            |> Filename.Array.Set.to_list_filter_map ~f:(fun fn ->
              let p = Path.relative_fname path fn in
              Option.some_if (filter p) p)
            |> Path.Set.of_list
          in
          let empty_directories =
            if Path.Set.is_empty files then Path.Set.singleton path else Path.Set.empty
          in
          Memo.return (files, empty_directories))
    in
    Dep.Set.of_source_files ~files ~empty_directories, files
;;

let files = files_with_filter ~filter:(Fun.const true)
