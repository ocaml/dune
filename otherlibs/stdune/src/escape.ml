module String = StringLabels

type quote =
  | Needs_quoting_with_length of int
  | No_quoting

let no_quoting_chars =
  Bytes.Ascii_set.of_predicate (function
    | '\"' | '\\' -> false
    | '!' .. '~' -> true
    | _ -> false)
;;

let quote_length s =
  let len = String.length s in
  let first =
    Bytes.skip_while_ascii_set_unchecked
      (Bytes.unsafe_of_string s)
      ~pos:0
      ~len
      no_quoting_chars
  in
  if first = len
  then No_quoting
  else (
    let n = ref first in
    for i = first to len - 1 do
      n
      := !n
         +
         match String.unsafe_get s i with
         | '\"' | '\\' | '\n' | '\t' | '\r' | '\b' -> 2
         | ' ' .. '~' -> 1
         | _ -> 4
    done;
    Needs_quoting_with_length !n)
;;

let escape_to s ~dst:s' ~ofs =
  let n = ref ofs in
  let len = String.length s in
  for i = 0 to len - 1 do
    (match String.unsafe_get s i with
     | ('\"' | '\\') as c ->
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n c
     | '\n' ->
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n 'n'
     | '\t' ->
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n 't'
     | '\r' ->
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n 'r'
     | '\b' ->
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n 'b'
     | ' ' .. '~' as c -> Bytes.unsafe_set s' !n c
     | c ->
       let a = Char.code c in
       Bytes.unsafe_set s' !n '\\';
       incr n;
       Bytes.unsafe_set s' !n (Char.unsafe_chr (48 + (a / 100)));
       incr n;
       Bytes.unsafe_set s' !n (Char.unsafe_chr (48 + (a / 10 mod 10)));
       incr n;
       Bytes.unsafe_set s' !n (Char.unsafe_chr (48 + (a mod 10))));
    incr n
  done
;;

(* Surround [s] with quotes, escaping it if necessary. *)
let quote_if_needed s =
  let len = String.length s in
  match quote_length s with
  | No_quoting -> if s = "" then "\"\"" else s
  | Needs_quoting_with_length n ->
    let s' = Bytes.create (n + 2) in
    Bytes.unsafe_set s' 0 '"';
    if len = 0 || n > len
    then escape_to s ~dst:s' ~ofs:1
    else Bytes.blit_string ~src:s ~src_pos:0 ~dst:s' ~dst_pos:1 ~len;
    Bytes.unsafe_set s' (n + 1) '"';
    Bytes.unsafe_to_string s'
;;
