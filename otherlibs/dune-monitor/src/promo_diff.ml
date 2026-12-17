open Import

type line =
  | Header of string
  | Hunk of string
  | Context of string
  | Removed of string
  | Added of string
  | Note of string

let max_file_bytes = 64 * 1024
let max_diff_lines = 400
let context_lines = 2

let read_fd_bounded ~size fd =
  let buf = Buffer.create size in
  let chunk = Bytes.create 4096 in
  let limit = max_file_bytes + 1 in
  let rec loop total =
    if total >= limit
    then `Too_large total
    else (
      let want = min (Bytes.length chunk) (limit - total) in
      match Unix.read fd chunk 0 want with
      | 0 -> `Content (Buffer.contents buf)
      | n ->
        Buffer.add_subbytes buf chunk 0 n;
        loop (total + n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop total)
  in
  loop 0
;;

let read_bounded path =
  try
    Exn.protectx
      (Unix.openfile path [ Unix.O_RDONLY; Unix.O_NONBLOCK ] 0)
      ~finally:Unix.close
      ~f:(fun fd ->
        let st = Unix.fstat fd in
        if st.Unix.st_kind <> Unix.S_REG
        then Error "not a regular file"
        else if st.Unix.st_size > max_file_bytes
        then Ok (`Too_large st.Unix.st_size)
        else (
          match read_fd_bounded ~size:st.Unix.st_size fd with
          | `Too_large n -> Ok (`Too_large n)
          | `Content content ->
            if String.contains content '\000' then Ok `Binary else Ok (`Content content)))
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok `Missing
  | Unix.Unix_error (err, _, _) -> Error (Unix.error_message err)
;;

type op =
  | Keep of string
  | Del of string
  | Add of string

let lcs_ops a b =
  let a = Array.of_list a in
  let b = Array.of_list b in
  let m = Array.length a in
  let n = Array.length b in
  let dp = Array.init (m + 1) ~f:(fun _ -> Array.make (n + 1) 0) in
  for i = m - 1 downto 0 do
    for j = n - 1 downto 0 do
      dp.(i).(j)
      <- (if String.equal a.(i) b.(j)
          then dp.(i + 1).(j + 1) + 1
          else max dp.(i + 1).(j) dp.(i).(j + 1))
    done
  done;
  let rec backtrack acc i j =
    if i = m && j = n
    then List.rev acc
    else if i < m && j < n && String.equal a.(i) b.(j)
    then backtrack (Keep a.(i) :: acc) (i + 1) (j + 1)
    else if i < m && (j = n || dp.(i + 1).(j) >= dp.(i).(j + 1))
    then backtrack (Del a.(i) :: acc) (i + 1) j
    else backtrack (Add b.(j) :: acc) i (j + 1)
  in
  backtrack [] 0 0
;;

let diff_lines src dst =
  if List.length src + List.length dst > max_diff_lines
  then
    [ Note
        (Printf.sprintf
           "(diff omitted: %d -> %d lines exceeds inline preview limit)"
           (List.length src)
           (List.length dst))
    ]
  else (
    let ops = Array.of_list (lcs_ops src dst) in
    let len = Array.length ops in
    let changed = Array.make len false in
    for i = 0 to len - 1 do
      match ops.(i) with
      | Keep _ -> ()
      | Del _ | Add _ ->
        let lo = max 0 (i - context_lines) in
        let hi = min (len - 1) (i + context_lines) in
        for k = lo to hi do
          changed.(k) <- true
        done
    done;
    let out = ref [] in
    let in_hunk = ref false in
    let src_line = ref 1 in
    let dst_line = ref 1 in
    for i = 0 to len - 1 do
      let op = ops.(i) in
      if changed.(i)
      then (
        if not !in_hunk
        then (
          in_hunk := true;
          out := Hunk (Printf.sprintf "@@ -%d +%d @@" !src_line !dst_line) :: !out);
        match op with
        | Keep s -> out := Context s :: !out
        | Del s -> out := Removed s :: !out
        | Add s -> out := Added s :: !out)
      else in_hunk := false;
      match op with
      | Keep _ ->
        incr src_line;
        incr dst_line
      | Del _ -> incr src_line
      | Add _ -> incr dst_line
    done;
    List.rev !out)
;;

let whitespace_only_diff_note ~src ~dst =
  let src_nl = String.ends_with ~suffix:"\n" src in
  let dst_nl = String.ends_with ~suffix:"\n" dst in
  let nl_diff = not (Bool.equal src_nl dst_nl) in
  let crlf_diff =
    not (Bool.equal (String.contains src '\r') (String.contains dst '\r'))
  in
  match nl_diff, crlf_diff with
  | true, true -> "(files differ only in line endings and trailing newline)"
  | true, false ->
    if src_nl
    then "(files differ only in trailing newline: removed in build target)"
    else "(files differ only in trailing newline: added in build target)"
  | false, true -> "(files differ only in line endings: CRLF vs LF)"
  | false, false -> "(files differ only in line endings)"
;;

let first_diff_in_lines src dst =
  let rec loop line src dst =
    match src, dst with
    | s :: ss, d :: ds when String.equal s d -> loop (line + 1) ss ds
    | _ :: _, _ -> Some line
    | [], _ :: _ -> Some (max 1 (line - 1))
    | [], [] -> None
  in
  loop 1 src dst
;;

let first_diff_line
      ({ Dune_rpc.Private.Diagnostic.Promotion.in_source; in_build } :
        Dune_rpc.Private.Diagnostic.Promotion.t)
  =
  match read_bounded in_source, read_bounded in_build with
  | Ok (`Content src), Ok (`Content dst) ->
    if String.equal src dst
    then None
    else first_diff_in_lines (String.split_lines src) (String.split_lines dst)
  | Ok (`Content _), Ok `Missing -> Some 1
  | (Error _ | Ok (`Binary | `Too_large _ | `Missing)), _
  | _, (Error _ | Ok (`Binary | `Too_large _)) -> None
;;

let of_paths ~source ~correction =
  let body =
    match read_bounded source, read_bounded correction with
    | Error msg, _ -> [ Note ("Cannot read source: " ^ msg) ]
    | _, Error msg -> [ Note ("Cannot read build target: " ^ msg) ]
    | Ok `Binary, _ | _, Ok `Binary -> [ Note "(binary file diff omitted)" ]
    | Ok (`Too_large n), _ | _, Ok (`Too_large n) ->
      [ Note (Printf.sprintf "(file too large for inline diff: %d bytes)" n) ]
    | Ok `Missing, Ok `Missing -> [ Note "(both files missing)" ]
    | Ok `Missing, Ok (`Content "") ->
      [ Note "(source file missing; build target is empty)" ]
    | Ok (`Content ""), Ok `Missing ->
      [ Note "(source file is empty; build target missing)" ]
    | Ok `Missing, Ok (`Content dst) -> diff_lines [] (String.split_lines dst)
    | Ok (`Content src), Ok `Missing -> diff_lines (String.split_lines src) []
    | Ok (`Content src), Ok (`Content dst) ->
      if String.equal src dst
      then [ Note "(files are identical)" ]
      else (
        let src_lines = String.split_lines src in
        let dst_lines = String.split_lines dst in
        if List.equal String.equal src_lines dst_lines
        then [ Note (whitespace_only_diff_note ~src ~dst) ]
        else diff_lines src_lines dst_lines)
  in
  Header ("--- " ^ source) :: Header ("+++ " ^ correction) :: body
;;

let of_promotion (promo : Dune_rpc.Private.Diagnostic.Promotion.t) =
  of_paths ~source:promo.in_source ~correction:promo.in_build
;;

let render lines =
  let header_attr = A.(st bold ++ fg yellow) in
  let hunk_attr = A.(fg cyan) in
  let del_attr = A.(fg red) in
  let add_attr = A.(fg green) in
  let ctx_attr = A.(fg lightblack) in
  List.map lines ~f:(fun line ->
    let attr, prefix, s =
      match line with
      | Header s -> header_attr, "  ", s
      | Hunk s -> hunk_attr, "  ", s
      | Context s -> ctx_attr, "   ", s
      | Removed s -> del_attr, "  -", s
      | Added s -> add_attr, "  +", s
      | Note s -> ctx_attr, "  ", s
    in
    I.string attr (prefix ^ Drawing.sanitize_string s))
  |> I.vcat
;;
