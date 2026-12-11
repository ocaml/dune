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

let read_bounded path =
  if not (Sys.file_exists path)
  then Ok `Missing
  else (
    try
      let st = Unix.stat path in
      if st.Unix.st_size > max_file_bytes
      then Ok (`Too_large st.Unix.st_size)
      else (
        match Io.String_path.read_file path with
        | Error exn -> Error (Printexc.to_string exn)
        | Ok content ->
          if String.contains content '\000'
          then Ok `Binary
          else Ok (`Lines (String.split_lines content)))
    with
    | Sys_error msg -> Error msg
    | Unix.Unix_error (err, _, _) -> Error (Unix.error_message err))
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
    else if j < n && (i = m || dp.(i).(j + 1) >= dp.(i + 1).(j))
    then backtrack (Add b.(j) :: acc) i (j + 1)
    else backtrack (Del a.(i) :: acc) (i + 1) j
  in
  backtrack [] 0 0
;;

let diff_lines ~src_name ~dst_name src dst =
  let header = [ Header ("--- " ^ src_name); Header ("+++ " ^ dst_name) ] in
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
      if changed.(i)
      then (
        if not !in_hunk
        then (
          in_hunk := true;
          out := Hunk (Printf.sprintf "@@ -%d +%d @@" !src_line !dst_line) :: !out);
        match ops.(i) with
        | Keep s ->
          out := Context s :: !out;
          incr src_line;
          incr dst_line
        | Del s ->
          out := Removed s :: !out;
          incr src_line
        | Add s ->
          out := Added s :: !out;
          incr dst_line)
      else (
        in_hunk := false;
        match ops.(i) with
        | Keep _ ->
          incr src_line;
          incr dst_line
        | Del _ -> incr src_line
        | Add _ -> incr dst_line)
    done;
    header @ List.rev !out)
;;

let of_promotion (promo : Dune_rpc.Private.Diagnostic.Promotion.t) =
  let src_name = promo.in_source in
  let dst_name = promo.in_build in
  let header = [ Header ("--- " ^ src_name); Header ("+++ " ^ dst_name) ] in
  match read_bounded src_name, read_bounded dst_name with
  | Error msg, _ -> header @ [ Note ("Cannot read source: " ^ msg) ]
  | _, Error msg -> header @ [ Note ("Cannot read build target: " ^ msg) ]
  | Ok `Binary, _ | _, Ok `Binary -> header @ [ Note "(binary file diff omitted)" ]
  | Ok (`Too_large n), _ | _, Ok (`Too_large n) ->
    header @ [ Note (Printf.sprintf "(file too large for inline diff: %d bytes)" n) ]
  | Ok `Missing, Ok `Missing -> header @ [ Note "(both files missing)" ]
  | Ok `Missing, Ok (`Lines dst) -> diff_lines ~src_name ~dst_name [] dst
  | Ok (`Lines src), Ok `Missing -> diff_lines ~src_name ~dst_name src []
  | Ok (`Lines src), Ok (`Lines dst) -> diff_lines ~src_name ~dst_name src dst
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
