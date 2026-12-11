open Import
open Lwt.Syntax

type target =
  { file : Path.External.t
  ; line : int option
  }

type command =
  { prog : string
  ; args : string list
  }

let non_empty_trimmed s =
  let s = String.trim s in
  if String.is_empty s then None else Some s
;;

let resolve_editor ~env =
  match Option.bind (env "VISUAL") ~f:non_empty_trimmed with
  | Some _ as ed -> ed
  | None -> Option.bind (env "EDITOR") ~f:non_empty_trimmed
;;

let target_of_loc ~workspace_root (loc : Lexbuf.Loc.t) =
  let fname = String.trim loc.start.pos_fname in
  if String.is_empty fname
  then None
  else (
    let file =
      if Filename.is_relative fname
      then Path.External.relative workspace_root fname
      else Path.External.of_string fname
    in
    let line = if loc.start.pos_lnum > 0 then Some loc.start.pos_lnum else None in
    Some { file; line })
;;

let build_command ~editor { file; line } =
  match String.extract_blank_separated_words editor with
  | [] -> None
  | prog :: extra ->
    let file_s = Path.External.to_string file in
    let target_args =
      match line, Filename.basename prog with
      | None, _ -> [ file_s ]
      | Some l, ("code" | "code-insiders" | "cursor" | "codium") ->
        [ "--goto"; Printf.sprintf "%s:%d" file_s l ]
      | Some l, ("subl" | "zed" | "hx" | "helix") -> [ Printf.sprintf "%s:%d" file_s l ]
      | Some l, _ -> [ Printf.sprintf "+%d" l; file_s ]
    in
    Some { prog; args = extra @ target_args }
;;

let command_for_loc ~env ~workspace_root loc =
  match resolve_editor ~env with
  | None -> Error "Set $VISUAL or $EDITOR to open files."
  | Some editor ->
    (match target_of_loc ~workspace_root loc with
     | None -> Error "Selected diagnostic has no file path."
     | Some target ->
       (match build_command ~editor target with
        | None -> Error "Invalid $VISUAL/$EDITOR value."
        | Some cmd -> Ok cmd))
;;

let run { prog; args } =
  Lwt.catch
    (fun () ->
       let argv = Array.of_list (prog :: args) in
       let+ status = Lwt_process.exec ("", argv) in
       match status with
       | Unix.WEXITED 0 -> Ok ()
       | Unix.WEXITED code ->
         Error (Printf.sprintf "Editor %S exited with code %d." prog code)
       | Unix.WSIGNALED sig_num ->
         Error (Printf.sprintf "Editor %S killed by signal %d." prog sig_num)
       | Unix.WSTOPPED sig_num ->
         Error (Printf.sprintf "Editor %S stopped by signal %d." prog sig_num))
    (function
      | Unix.Unix_error (err, _, _) ->
        Lwt.return_error
          (Printf.sprintf "Failed to launch editor %S: %s" prog (Unix.error_message err))
      | exn -> Lwt.fail exn)
;;
