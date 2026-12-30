let next_valid_utf8_multibyte_len s i =
  if Char.code (String.unsafe_get s i) < 128
  then None
  else (
    let decode = String.get_utf_8_uchar s i in
    if Uchar.utf_decode_is_valid decode
    then (
      let len = Uchar.utf_decode_length decode in
      if len > 1 then Some len else None)
    else None)
;;

let unescaped_ascii_chars =
  Bytes.Ascii_set.of_predicate (function
    | '\"' | '\\' | '%' -> false
    | ' ' .. '~' -> true
    | _ -> false)
;;

let quote_length s =
  let len = String.length s in
  let first =
    Bytes.skip_while_ascii_set_unchecked
      (Bytes.unsafe_of_string s)
      ~pos:0
      ~len
      unescaped_ascii_chars
  in
  if first = len
  then len
  else (
    let n = ref first in
    let i = ref first in
    while !i < len do
      (n
       := !n
          +
          match String.unsafe_get s !i with
          | '\"' | '\\' | '\n' | '\t' | '\r' | '\b' -> 2
          | '%' -> if !i + 1 < len && s.[!i + 1] = '{' then 2 else 1
          | ' ' .. '~' -> 1
          | _ ->
            (match next_valid_utf8_multibyte_len s !i with
             | Some uchar_len ->
               i := !i + uchar_len - 1;
               uchar_len
             | None -> 4));
      incr i
    done;
    !n)
;;

let escape_to s ~dst:s' ~ofs =
  let n = ref ofs in
  let escape dst pos c =
    Bytes.unsafe_set dst pos '\\';
    let pos = pos + 1 in
    Bytes.unsafe_set dst pos c;
    pos
  in
  let len = String.length s in
  let i = ref 0 in
  while !i < len do
    (match String.unsafe_get s !i with
     | ('\"' | '\\') as c -> n := escape s' !n c
     | '\n' -> n := escape s' !n 'n'
     | '\t' -> n := escape s' !n 't'
     | '\r' -> n := escape s' !n 'r'
     | '\b' -> n := escape s' !n 'b'
     | '%' when !i + 1 < len && s.[!i + 1] = '{' -> n := escape s' !n '%'
     | ' ' .. '~' as c -> Bytes.unsafe_set s' !n c
     | c ->
       (match next_valid_utf8_multibyte_len s !i with
        | Some uchar_len ->
          Bytes.unsafe_set s' !n (String.unsafe_get s !i);
          Bytes.unsafe_set s' (!n + 1) (String.unsafe_get s (!i + 1));
          if uchar_len > 2
          then Bytes.unsafe_set s' (!n + 2) (String.unsafe_get s (!i + 2));
          if uchar_len > 3
          then Bytes.unsafe_set s' (!n + 3) (String.unsafe_get s (!i + 3));
          n := !n + uchar_len - 1;
          i := !i + uchar_len - 1
        | None ->
          let a = Char.code c in
          n := escape s' !n (Char.unsafe_chr (48 + (a / 100)));
          incr n;
          Bytes.unsafe_set s' !n (Char.unsafe_chr (48 + (a / 10 mod 10)));
          incr n;
          Bytes.unsafe_set s' !n (Char.unsafe_chr (48 + (a mod 10)))));
    incr n;
    incr i
  done
;;

(* Escape [s] if needed. *)
let escaped s =
  let n = quote_length s in
  if n = 0 || n > String.length s
  then (
    let s' = Bytes.create n in
    escape_to s ~dst:s' ~ofs:0;
    Bytes.unsafe_to_string s')
  else s
;;

(* Surround [s] with quotes, escaping it if necessary. *)
let quoted s =
  let len = String.length s in
  let n = quote_length s in
  let s' = Bytes.create (n + 2) in
  Bytes.unsafe_set s' 0 '"';
  if len = 0 || n > len
  then escape_to s ~dst:s' ~ofs:1
  else Bytes.blit_string ~src:s ~src_pos:0 ~dst:s' ~dst_pos:1 ~len;
  Bytes.unsafe_set s' (n + 1) '"';
  Bytes.unsafe_to_string s'
;;
