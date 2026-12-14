open Import
open Lwt.Syntax

let max_bytes = 64 * 1024
let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode s =
  let len = String.length s in
  if len = 0
  then ""
  else (
    let out_len = (len + 2) / 3 * 4 in
    let out = Bytes.create out_len in
    let rec loop i j =
      if i < len
      then (
        let b0 = Char.code s.[i] in
        let has1 = i + 1 < len in
        let has2 = i + 2 < len in
        let b1 = if has1 then Char.code s.[i + 1] else 0 in
        let b2 = if has2 then Char.code s.[i + 2] else 0 in
        let n = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
        Bytes.set out j alphabet.[(n lsr 18) land 0x3f];
        Bytes.set out (j + 1) alphabet.[(n lsr 12) land 0x3f];
        Bytes.set out (j + 2) (if has1 then alphabet.[(n lsr 6) land 0x3f] else '=');
        Bytes.set out (j + 3) (if has2 then alphabet.[n land 0x3f] else '=');
        loop (i + 3) (j + 4))
    in
    loop 0 0;
    Bytes.unsafe_to_string out)
;;

let truncate_bytes ~max_bytes s =
  if String.length s <= max_bytes
  then s
  else (
    let rec start pos =
      if pos > 0 && Char.code s.[pos] land 0xc0 = 0x80 then start (pos - 1) else pos
    in
    let cut =
      if Char.code s.[max_bytes] land 0xc0 = 0x80
      then (
        let s0 = start (max_bytes - 1) in
        if max_bytes - s0 < 4 then s0 else max_bytes)
      else max_bytes
    in
    String.sub s ~pos:0 ~len:cut)
;;

let osc52_sequence ~tmux text =
  let payload = base64_encode (truncate_bytes ~max_bytes text) in
  if tmux
  then "\027Ptmux;\027\027]52;c;" ^ payload ^ "\007\027\\"
  else "\027]52;c;" ^ payload ^ "\007"
;;

let format_loc (loc : Lexbuf.Loc.t) =
  let { Lexbuf.Loc.start; _ } = loc in
  let { Lexing.pos_fname; pos_lnum; pos_bol; pos_cnum } = start in
  let fname = String.trim pos_fname in
  if String.is_empty fname
  then None
  else if pos_lnum <= 0
  then Some fname
  else (
    let col = pos_cnum - pos_bol + 1 in
    if col <= 0
    then Some (Printf.sprintf "%s:%d" fname pos_lnum)
    else Some (Printf.sprintf "%s:%d:%d" fname pos_lnum col))
;;

let write_osc52 fd ~tmux text =
  let seq = osc52_sequence ~tmux text in
  let len = String.length seq in
  Lwt.catch
    (fun () ->
       let lwt_fd = Lwt_unix.of_unix_file_descr fd in
       let rec loop pos =
         if pos >= len
         then Lwt.return_unit
         else
           let* written = Lwt_unix.write_string lwt_fd seq pos (len - pos) in
           if written <= 0 then Lwt.return_unit else loop (pos + written)
       in
       loop 0)
    (function
      | Unix.Unix_error _ -> Lwt.return_unit
      | exn -> Lwt.fail exn)
;;
