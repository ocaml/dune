open Stdune

(* similar format as dune subst *)
let version = Re.compile (Re.str "%%VERSION%%")

(* A template may describe several variants of a workflow. A line starting
   with [%%PR%%] or [%%MAIN%%] is kept, without the marker, only in that
   variant. Lines between [%%BEGIN PR%%] or [%%BEGIN MAIN%%] and [%%END%%] are
   kept only in that variant. *)
type variant =
  | Pr
  | Main

let line_marker = function
  | Pr -> "%%PR%%"
  | Main -> "%%MAIN%%"
;;

let begin_marker = function
  | Pr -> "%%BEGIN PR%%"
  | Main -> "%%BEGIN MAIN%%"
;;

let end_marker = "%%END%%"

let other = function
  | Pr -> Main
  | Main -> Pr
;;

let variant_name = function
  | Pr -> "pr"
  | Main -> "main"
;;

(* [in_block] is [Some keep] inside a block, where [keep] says whether the
   block belongs to [variant]. Any other line starting with [%%] is an
   error. *)
let select_variant variant content =
  let keep_line = line_marker variant in
  let drop_line = line_marker (other variant) in
  let in_block, lines =
    String.split_lines content
    |> List.fold_left ~init:(None, []) ~f:(fun (in_block, acc) line ->
      if not (String.starts_with line ~prefix:"%%")
      then (
        match in_block with
        | Some false -> in_block, acc
        | None | Some true -> in_block, line :: acc)
      else (
        match in_block with
        | None when String.equal line (begin_marker variant) -> Some true, acc
        | None when String.equal line (begin_marker (other variant)) -> Some false, acc
        | Some _ when String.equal line end_marker -> None, acc
        | None when String.starts_with line ~prefix:keep_line ->
          None, String.drop line (String.length keep_line) :: acc
        | None when String.starts_with line ~prefix:drop_line -> None, acc
        | None | Some _ -> User_error.raise [ Pp.textf "Unexpected marker line: %s" line ]))
  in
  (match in_block with
   | None -> ()
   | Some _ -> User_error.raise [ Pp.text "Unterminated %%BEGIN block" ]);
  List.rev_map lines ~f:(fun line -> line ^ "\n") |> String.concat ~sep:""
;;

let () =
  let variant, filename =
    match Sys.argv with
    | [| _; filename |] -> None, filename
    | [| _; "--variant"; "pr"; filename |] -> Some Pr, filename
    | [| _; "--variant"; "main"; filename |] -> Some Main, filename
    | _ ->
      User_error.raise [ Pp.text "Usage: update_version.exe [--variant pr|main] FILE" ]
  in
  let filepath = Path.of_filename_relative_to_initial_cwd filename in
  let content = Io.read_file_exn filepath in
  let major, minor = Dune_rpc.Private.Version.latest in
  let version_string = sprintf "%d.%d.0" major minor in
  let content = Re.replace_string version ~by:version_string content in
  match variant with
  | None ->
    Printf.printf "# This file is auto-generated. Edit %s instead\n" filename;
    Printf.printf "%s" content
  | Some variant ->
    Printf.printf
      "# This file is auto-generated from %s (%s variant). Edit %s instead\n"
      filename
      (variant_name variant)
      filename;
    Printf.printf "%s" (select_variant variant content)
;;
