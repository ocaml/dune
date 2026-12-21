open Import

type t =
  { dir : Path.Build.t
  ; path_to_root : Filename.t list
  ; files : Filename.Array.Set.t
  ; source_dir : Source_tree.Dir.t option
  ; stanzas : Stanza.t list
  }

open Memo.O

let source_location path = Path.Build.drop_build_context_exn path |> Path.source
let source_tree_dir ~dir = Source_tree.find_dir (Path.Build.drop_build_context_exn dir)

let source_files ~dir =
  source_tree_dir ~dir
  >>| function
  | None -> Path.Build.Set.empty
  | Some source_dir ->
    Source_tree.Dir.filenames source_dir
    |> Filename.Array.Set.to_list
    |> Path.Build.Set.of_list_map ~f:(Path.Build.relative_fname dir)
;;

let source_file_exists file =
  let+ dir = source_tree_dir ~dir:(Path.Build.parent_exn file) in
  match dir with
  | None -> false
  | Some dir ->
    Filename.Array.Set.mem (Source_tree.Dir.filenames dir) (Path.Build.basename file)
;;
