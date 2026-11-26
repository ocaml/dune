open Import

type t =
  { dir : Path.Build.t
  ; path_to_root : Filename.t list
  ; files : Filename.Array.Set.t
  ; source_dir : Source_tree.Dir.t option
  ; stanzas : Stanza.t list
  }

open Memo.O

let source_location path =
  match Pkg_rules.package_of_artifact_path path with
  | Some _ -> Path.build path
  | None -> Path.Build.drop_build_context_exn path |> Path.source
;;

let source_tree_dir ~dir =
  match Install.Context.of_path dir with
  | None -> Memo.return None
  | Some context ->
    let* native =
      let* valid = Per_context.valid context in
      if not valid
      then Memo.return false
      else (
        match Pkg_rules.package_of_artifact_path dir with
        | None -> Memo.return true
        | Some package ->
          Pkg_rules.find_locked context package
          >>| (function
           | Pkg_rules.Native _ -> true
           | Pkg_rules.Opaque _ | Pkg_rules.Not_locked -> false))
    in
    if native then Pkg_rules.find_build_dir dir else Memo.return None
;;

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
