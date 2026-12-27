open Stdune

(* Wrapper around the vendored [Patch] library that raises
   [User_error.E] directly instead of letting raw exceptions escape. *)
module Patch = struct
  include Patch

  let parse ~loc ~p data =
    match parse ~p data with
    | exception Parse_error { msg; lines } ->
      User_error.raise
        ~loc
        (Pp.textf "Failed to parse patch: %s" msg
         :: List.map lines ~f:(fun line -> Pp.seq (Pp.text "| ") (Pp.verbatim line)))
    | exception Failure msg ->
      User_error.raise ~loc [ Pp.textf "Invalid patch file: %s" msg ]
    | patches -> patches
  ;;

  let apply ~file ~cleanly filedata diff =
    match patch ~cleanly filedata diff with
    | exception Invalid_argument _ ->
      User_error.raise
        [ Pp.textf
            "Patch could not be applied to %S: hunk does not match file contents"
            file
        ]
    | exception Failure msg ->
      User_error.raise [ Pp.textf "Patch could not be applied to %S: %s" file msg ]
    | result -> result
  ;;
end

let git_header_re = Re.compile @@ Re.seq [ Re.bol; Re.str "diff --git " ]

let parse_hunk_counts line =
  let parse_side ~sign s =
    match String.drop_prefix s ~prefix:sign with
    | None -> None
    | Some rest ->
      (match String.lsplit2 rest ~on:',' with
       | Some (start, len) ->
         (match Int.of_string start, Int.of_string len with
          | Some _, Some len when len >= 0 -> Some len
          | _ -> None)
       | None ->
         (match Int.of_string rest with
          | Some _ -> Some 1
          | None -> None))
  in
  match String.drop_prefix line ~prefix:"@@ " with
  | None -> None
  | Some rest ->
    (match String.lsplit2 rest ~on:'@' with
     | None -> None
     | Some (counts, _) ->
       (match String.lsplit2 (String.trim counts) ~on:' ' with
        | None -> None
        | Some (mine, theirs) ->
          (match parse_side ~sign:"-" mine, parse_side ~sign:"+" theirs with
           | Some m, Some t -> Some (m, t)
           | _ -> None)))
;;

(* CR-soon alizter: this truncates unquoted filenames at the first
   space. Fixing this properly requires parsing the [diff --git]
   header where filenames with spaces are unambiguous. *)
let extract_header_filename ~prefix line =
  let line = String.drop_suffix_if_exists line ~suffix:"\r" in
  match String.drop_prefix line ~prefix with
  | None -> None
  | Some rest ->
    let len = String.length rest in
    let rec find_end i =
      if i = len
      then i
      else (
        match rest.[i] with
        | ' ' | '\t' | '\r' | '\n' -> i
        | _ -> find_end (i + 1))
    in
    let stop = find_end 0 in
    if stop = 0 then None else Some (String.sub rest ~pos:0 ~len:stop)
;;

let header_pairs patch_string =
  let rec outside acc = function
    | [] -> List.rev acc
    | line :: rest ->
      (match parse_hunk_counts line with
       | Some (m, t) -> inside acc m t rest
       | None ->
         (match extract_header_filename ~prefix:"--- " line, rest with
          | Some old_file, next :: tl ->
            (match extract_header_filename ~prefix:"+++ " next with
             | Some new_file -> outside ((old_file, new_file) :: acc) tl
             | None -> outside acc rest)
          | _ -> outside acc rest))
  and inside acc m t lines =
    if m = 0 && t = 0
    then outside acc lines
    else (
      match lines with
      | [] -> List.rev acc
      | line :: rest ->
        let len = String.length line in
        if len = 0
        then if m > 0 && t > 0 then inside acc (m - 1) (t - 1) rest else outside acc lines
        else (
          match line.[0] with
          | '-' when m > 0 -> inside acc (m - 1) t rest
          | '+' when t > 0 -> inside acc m (t - 1) rest
          | '\\' -> inside acc m t rest
          | (' ' | '\t') when m > 0 && t > 0 -> inside acc (m - 1) (t - 1) rest
          | _ -> outside acc lines))
  in
  outside [] (String.split patch_string ~on:'\n')
;;

let disambiguate_git_header_filenames patch_string =
  let add_tab line =
    if String.contains line '\t'
    then line
    else if String.ends_with line ~suffix:"\r"
    then String.drop_suffix_if_exists line ~suffix:"\r" ^ "\t\r"
    else line ^ "\t"
  in
  let rec loop in_git_header acc = function
    | [] -> List.rev acc
    | line :: lines ->
      if String.starts_with line ~prefix:"diff --git "
      then loop true (line :: acc) lines
      else if in_git_header && String.starts_with line ~prefix:"--- "
      then loop true (add_tab line :: acc) lines
      else if in_git_header && String.starts_with line ~prefix:"+++ "
      then loop false (add_tab line :: acc) lines
      else if in_git_header && String.starts_with line ~prefix:"@@"
      then loop false (line :: acc) lines
      else loop in_git_header (line :: acc) lines
  in
  String.split patch_string ~on:'\n' |> loop false [] |> String.concat ~sep:"\n"
;;

let prefix_of_patch ~patch_loc patch_string =
  header_pairs patch_string
  |> List.filter_map ~f:(fun (old_file, new_file) ->
    let validate_as_path file =
      if not (Filename.is_relative file)
      then
        User_error.raise
          ~loc:patch_loc
          [ Pp.textf "Absolute path %S in patch file is not allowed." file ]
      else (
        let path = Path.Local.parse_string_exn ~loc:patch_loc file in
        if Path.Local.is_root path
        then
          User_error.raise
            ~loc:patch_loc
            [ Pp.textf "Directory %S in patch file is invalid." file ];
        path)
    in
    let prefix file =
      match validate_as_path file |> Path.Local.split_first_component with
      | Some (_, suffix) when not (Path.Local.is_root suffix) -> 1
      | Some _ | None -> 0
    in
    match old_file = "/dev/null", new_file = "/dev/null" with
    (* when both files are /dev/null we don't care about the patch. *)
    | true, true -> None
    | true, false ->
      (* Create file *)
      Some (prefix new_file)
    | false, true ->
      (* Delete file *)
      Some (prefix old_file)
    | false, false ->
      let old_path = validate_as_path old_file in
      let new_path = validate_as_path new_file in
      let prefix =
        match
          ( Path.Local.split_first_component old_path
          , Path.Local.split_first_component new_path )
        with
        | Some (_, old_suffix), Some (_, new_suffix)
          when (not (Path.Local.is_root old_suffix))
               && not (Path.Local.is_root new_suffix) ->
          (* Both files have prefixes and suffixes are not empty *)
          1
        | _, _ -> 0
      in
      (* Replace file *)
      Some prefix)
  |> List.min ~f:Int.compare
  (* Git extension patches (e.g. rename-only) may lack ---/+++ lines;
     default to p=1 when a [diff --git] header is present. *)
  |> Option.value ~default:(if Re.execp git_header_re patch_string then 1 else 0)
;;

let parse_patches ~loc ~patch_file patch_contents =
  (* Empty patches are treated as a no-op *)
  if String.is_empty (String.trim patch_contents)
  then []
  else (
    let patch_loc = Loc.in_file patch_file in
    let p = prefix_of_patch ~patch_loc patch_contents in
    let patch_contents = disambiguate_git_header_filenames patch_contents in
    match Patch.parse ~loc ~p patch_contents with
    | [] ->
      User_error.raise
        ~loc
        [ Pp.text
            "Could not parse the patch file. Only unified diff format is supported. \
             Context diffs and ed commands are not supported."
        ]
    | patches -> patches)
;;

let write_patch_result ~file target_path = function
  | Some contents -> Io.write_file_exn target_path contents
  | None ->
    Code_error.raise
      "Patch.patch returned None for non-delete"
      [ "file", Dyn.string file ]
;;

let apply_patches ~dir patches =
  let resolve filename = Path.append_local dir (Path.Local.of_string filename) in
  (* Fuzzy offset matching [cleanly = false] is enabled for two reasons: (1) it
     matches opam's behaviour  and (2) it makes life easier for some packages,
     such as OxCaml.*)
  let cleanly = false in
  List.iter patches ~f:(fun (patch : Patch.t) ->
    match patch.operation with
    | Delete filename | Git_ext (_, filename, Delete_only) ->
      Fpath.unlink_no_err (Path.to_string (resolve filename))
    | Create filename | Git_ext (_, filename, Create_only) ->
      let target = resolve filename in
      Path.mkdir_p (Path.parent_exn target);
      Patch.apply ~file:filename ~cleanly None patch
      |> write_patch_result ~file:filename target
    | Edit (old_file, new_file) ->
      (* CR-someday alizter: package rules currently use copy
         sandboxing. If we switch to symlink or hardlink sandboxing,
         we should apply the patch atomically to avoid modifying
         shared targets through symlinks/hardlinks. *)
      let source = resolve old_file in
      if Fpath.exists (Path.to_string source)
      then (
        let contents = Io.read_file_exn source in
        Patch.apply ~file:old_file ~cleanly (Some contents) patch
        |> write_patch_result ~file:old_file (resolve new_file))
      else
        User_error.raise [ Pp.textf "Cannot edit file %S: file does not exist" old_file ]
    | Git_ext (old_file, new_file, Rename_only (_, _)) ->
      let source = resolve old_file in
      if Fpath.exists (Path.to_string source)
      then Fpath.rename_exn (Path.to_string source) (Path.to_string (resolve new_file))
      else
        User_error.raise
          [ Pp.textf "Cannot rename file %S: file does not exist" old_file ])
;;

let exec ~loc ~dir ~patch =
  let open Fiber.O in
  let+ () = Fiber.return () in
  Io.read_file_exn patch |> parse_patches ~loc ~patch_file:patch |> apply_patches ~dir
;;

module Action = Dune_engine.Action_ext.Make (struct
    open Dune_engine

    type ('path, 'target) t = 'path

    let name = "patch"
    let version = 3
    let runs_process = false
    let can_run_in_action_runner = false
    let bimap patch f _ = f patch
    let is_useful_to_memoize = true
    let encode patch input _ : Sexp.t = input patch

    let action patch ~(ectx : Action.context) ~(eenv : Action.env) =
      exec ~loc:ectx.rule_loc ~dir:eenv.working_dir ~patch
    ;;
  end)

let action ~patch = Action.action patch

module For_tests = struct
  let prefix_of_patch = prefix_of_patch
  let parse_patches = parse_patches
  let apply_patches = apply_patches
  let exec = exec
end
