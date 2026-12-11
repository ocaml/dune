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

let read_fd_bounded fd =
  let buf = Buffer.create 1024 in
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
    let fd = Unix.openfile path [ Unix.O_RDONLY; Unix.O_NONBLOCK ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
         let st = Unix.fstat fd in
         if st.Unix.st_kind <> Unix.S_REG
         then Error "not a regular file"
         else if st.Unix.st_size > max_file_bytes
         then Ok (`Too_large st.Unix.st_size)
         else (
           match read_fd_bounded fd with
           | `Too_large n -> Ok (`Too_large n)
           | `Content content ->
             if String.contains content '\000' then Ok `Binary else Ok (`Content content)))
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok `Missing
  | Unix.Unix_error (err, _, _) -> Error (Unix.error_message err)
  | Sys_error msg -> Error msg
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

let diff_header ~src_name ~dst_name =
  [ Header ("--- " ^ src_name); Header ("+++ " ^ dst_name) ]
;;

let diff_lines ~src_name ~dst_name src dst =
  let header = diff_header ~src_name ~dst_name in
  if List.equal String.equal src dst
  then header @ [ Note "(files are identical)" ]
  else if List.length src + List.length dst > max_diff_lines
  then
    header
    @ [ Note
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
    header @ List.rev !out)
;;

let ends_with_newline s =
  let len = String.length s in
  len > 0 && Char.equal s.[len - 1] '\n'
;;

let whitespace_only_diff_note ~src ~dst =
  let nl_diff = not (Bool.equal (ends_with_newline src) (ends_with_newline dst)) in
  let crlf_diff =
    not (Bool.equal (String.contains src '\r') (String.contains dst '\r'))
  in
  match nl_diff, crlf_diff with
  | true, true -> "(files differ only in line endings and trailing newline)"
  | true, false ->
    if ends_with_newline src
    then "(files differ only in trailing newline: removed in build target)"
    else "(files differ only in trailing newline: added in build target)"
  | false, true -> "(files differ only in line endings: CRLF vs LF)"
  | false, false -> "(files differ only in line endings)"
;;

let of_promotion (promo : Dune_rpc.Private.Diagnostic.Promotion.t) =
  let src_name = promo.in_source in
  let dst_name = promo.in_build in
  let header = diff_header ~src_name ~dst_name in
  match read_bounded src_name, read_bounded dst_name with
  | Error msg, _ -> header @ [ Note ("Cannot read source: " ^ msg) ]
  | _, Error msg -> header @ [ Note ("Cannot read build target: " ^ msg) ]
  | Ok `Binary, _ | _, Ok `Binary -> header @ [ Note "(binary file diff omitted)" ]
  | Ok (`Too_large n), _ | _, Ok (`Too_large n) ->
    header @ [ Note (Printf.sprintf "(file too large for inline diff: %d bytes)" n) ]
  | Ok `Missing, Ok `Missing -> header @ [ Note "(both files missing)" ]
  | Ok `Missing, Ok (`Content "") ->
    header @ [ Note "(source file missing; build target is empty)" ]
  | Ok (`Content ""), Ok `Missing ->
    header @ [ Note "(source file is empty; build target missing)" ]
  | Ok `Missing, Ok (`Content dst) ->
    diff_lines ~src_name ~dst_name [] (String.split_lines dst)
  | Ok (`Content src), Ok `Missing ->
    diff_lines ~src_name ~dst_name (String.split_lines src) []
  | Ok (`Content src), Ok (`Content dst) ->
    if String.equal src dst
    then header @ [ Note "(files are identical)" ]
    else (
      let src_lines = String.split_lines src in
      let dst_lines = String.split_lines dst in
      if List.equal String.equal src_lines dst_lines
      then header @ [ Note (whitespace_only_diff_note ~src ~dst) ]
      else diff_lines ~src_name ~dst_name src_lines dst_lines)
;;

let render lines =
  let header_attr = A.(st bold ++ fg yellow) in
  let hunk_attr = A.(fg cyan) in
  let del_attr = A.(fg red) in
  let add_attr = A.(fg green) in
  let ctx_attr = A.(fg lightblack) in
  List.map lines ~f:(function
    | Header s -> I.string header_attr ("  " ^ Drawing.sanitize_string s)
    | Hunk s -> I.string hunk_attr ("  " ^ Drawing.sanitize_string s)
    | Context s -> I.string ctx_attr ("   " ^ Drawing.sanitize_string s)
    | Removed s -> I.string del_attr ("  -" ^ Drawing.sanitize_string s)
    | Added s -> I.string add_attr ("  +" ^ Drawing.sanitize_string s)
    | Note s -> I.string ctx_attr ("  " ^ Drawing.sanitize_string s))
  |> I.vcat
;;
