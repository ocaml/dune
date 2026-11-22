open Import
open Memo.O

let source_dirs ~dir ~prefix =
  let rec loop dir source_dir prefix =
    let+ rest =
      Source_tree.Dir.sub_dirs source_dir
      |> Filename.Array.Map.to_list
      |> Memo.List.concat_map ~f:(fun (name, sub_dir) ->
        let* sub_dir = Source_tree.Dir.sub_dir_as_t sub_dir in
        loop (Path.Build.relative_fname dir name) sub_dir (Filename.append prefix name))
    in
    (dir, prefix) :: rest
  in
  match Path.Build.drop_build_context dir with
  | None -> Memo.return [ dir, prefix ]
  | Some source_dir ->
    Source_tree.find_dir source_dir
    >>= (function
     | None -> Memo.return [ dir, prefix ]
     | Some source_dir -> loop dir source_dir prefix)
;;

let recursive_dirs ~dir ~prefix =
  Build_system.directory_target_subdirs dir
  >>= function
  | None -> source_dirs ~dir ~prefix
  | Some subdirs ->
    let subdirs =
      List.map subdirs ~f:(fun rel ->
        ( Path.Build.append_local dir rel
        , List.fold_left (Path.Local.explode rel) ~init:prefix ~f:Filename.append ))
    in
    Memo.return ((dir, prefix) :: subdirs)
;;

let split_glob_string_into_parent_and_pattern ~loc glob_string =
  (* Extract the component of the string after the last path separator. This
     will be the entire string if it contains no path separators. *)
  let pattern_str = Filename.basename glob_string in
  (* Remove the pattern from the end of the string. This is done directly with
     string manipulation rather than [Filename.dirname] so that the result can
     be used to reconstruct strings representing paths to files matched by the
     glob in the style of the original glob. For example, the globs "*" and
     "./*" will match the same files, but we want the results of the latter to
     include the "./" prefix, but not the former. *)
  let prefix =
    match String.drop_suffix glob_string ~suffix:pattern_str with
    | Some x -> x
    | None ->
      User_error.raise
        ~loc
        [ Pp.textf "Invalid glob %S: missing filename pattern." glob_string ]
  in
  let parent_str = Filename.dirname glob_string in
  prefix, parent_str, pattern_str
;;

module Glob_dir = struct
  (* The directory component of a glob. Globs can either be relative to some
     base dir (typically the directory containing the dune file which contains
     the glob) or absolute. *)
  type t =
    | Absolute of Path.External.t
    | Relative of Path.Build.t
end

module Without_vars = struct
  (* A glob whose [String_with_vars.t] has been expanded. A [Glob.t] is a
     wildcard for matching filenames only, not entire paths. The [dir] field
     holds the directory component of the original glob whereas [prefix] holds the
     directory prefix exactly as it was written. E.g., for the glob
     "foo/bar/*.txt", [dir] would be "foo/bar" and [prefix] would be "foo/bar/". *)
  type t =
    { glob : Glob.t
    ; dir : Glob_dir.t
    ; prefix : string
    ; recursive : bool
    }

  (* Returns a list of pairs (file_selector, prefix), which correspond
     to each directory that will be searched for files matching the glob. If the
     glob is not recursive, this list will be of length 1. The returned file
     selectors will expand globs relative to [base_dir], and the corresponding
     prefixes are the paths to each directory relative to [base_dir] exactly as written in
     the glob. The relative paths are required to construct relative paths to the files
     found by expanding the glob. *)
  let file_selectors_with_prefixes { glob; dir; prefix; recursive } ~loc =
    match (dir : Glob_dir.t) with
    | Relative dir ->
      let make_file_selector (dir, prefix) =
        File_selector.of_glob ~dir:(Path.build dir) glob, prefix
      in
      if recursive
      then recursive_dirs ~dir ~prefix >>| List.map ~f:make_file_selector
      else Memo.return [ make_file_selector (dir, prefix) ]
    | Absolute dir ->
      if recursive
      then
        User_error.raise
          ~loc
          [ Pp.textf "Absolute paths in recursive globs are not supported." ]
      else Memo.return [ File_selector.of_glob ~dir:(Path.external_ dir) glob, prefix ]
  ;;
end

module Expanded = struct
  type t =
    { matches : string list
    ; prefix : string
    }

  let to_dyn { matches; prefix } =
    Dyn.record [ "matches", Dyn.list Dyn.string matches; "prefix", Dyn.string prefix ]
  ;;

  let matches { matches; _ } = matches
  let prefix { prefix; _ } = prefix
end

module Expand
    (M : Memo.S)
    (C : sig
       val collect_files : loc:Loc.t -> File_selector.t -> Filename_set.t M.t
     end) =
struct
  let expand_vars { Dep_conf.Glob_files.glob; recursive } ~f ~base_dir =
    let open M.O in
    let loc = String_with_vars.loc glob in
    let+ glob_str = f glob >>| Value.to_string ~dir:(Path.build base_dir) in
    let prefix, parent_str, pattern_str =
      split_glob_string_into_parent_and_pattern ~loc glob_str
    in
    let glob = Glob.of_string_exn loc pattern_str in
    let dir : Glob_dir.t =
      if Filename.is_relative parent_str
      then Relative (Path.Build.relative ~error_loc:loc base_dir parent_str)
      else Absolute (Path.External.of_string parent_str)
    in
    { Without_vars.glob; dir; prefix; recursive }
  ;;

  let expand (t : Dep_conf.Glob_files.t) ~f ~base_dir =
    let open M.O in
    let loc = String_with_vars.loc t.glob in
    let* without_vars = expand_vars t ~f ~base_dir in
    let+ matches =
      Without_vars.file_selectors_with_prefixes without_vars ~loc
      |> M.of_memo
      >>= M.List.concat_map ~f:(fun (file_selector, prefix) ->
        C.collect_files ~loc file_selector
        >>| Filename_set.filenames
        >>| Filename.Array.Set.to_list_map ~f:(fun filename ->
          Filename.append prefix filename))
      >>| List.sort ~compare:String.compare
    in
    { Expanded.matches; prefix = without_vars.prefix }
  ;;
end

let action_builder =
  let module Action_builder =
    Expand
      (Action_builder)
      (struct
        let collect_files = Action_builder.paths_matching
      end)
  in
  Action_builder.expand
;;

let memo =
  let module Memo =
    Expand
      (Memo)
      (struct
        let collect_files ~loc:_ = Build_system.eval_pred
      end)
  in
  Memo.expand
;;
