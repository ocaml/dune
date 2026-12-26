type t = A of string [@@unboxed]

let to_dyn (A s) =
  let open Dyn in
  variant "A" [ string s ]
;;

let equal (A a) (A b) = String.equal a b

let non_ascii_error_message =
  "Invalid atom: contains non-ASCII character(s). Atoms must only contain ASCII \
   characters."
;;

let simple_atom_chars =
  Bytes.Ascii_set.of_predicate (function
    | '%' | '"' | '(' | ')' | ';' | '\000' .. '\032' | '\127' .. '\255' -> false
    | _ -> true)
;;

let is_valid =
  let rec loop s i len =
    i = len
    ||
    match String.unsafe_get s i with
    | '%' -> after_percent s (i + 1) len
    | '"' | '(' | ')' | ';' | '\000' .. '\032' | '\127' .. '\255' -> false
    | _ -> loop s (i + 1) len
  and after_percent s i len =
    i = len
    ||
    match String.unsafe_get s i with
    | '%' -> after_percent s (i + 1) len
    | '"' | '(' | ')' | ';' | '\000' .. '\032' | '\127' .. '\255' | '{' -> false
    | _ -> loop s (i + 1) len
  in
  fun s ->
    let len = String.length s in
    if len = 0
    then false
    else (
      let i =
        Bytes.skip_while_ascii_set_unchecked
          (Bytes.unsafe_of_string s)
          ~pos:0
          ~len
          simple_atom_chars
      in
      i = len || (String.unsafe_get s i = '%' && after_percent s (i + 1) len))
;;

let of_string s =
  if is_valid s
  then A s
  else Code_error.raise "Dune_lang.Atom.of_string got invalid atom" [ "atom", String s ]
;;

let of_string_unchecked s = A s
let to_string (A s) = s
let repr = Repr.view Repr.string ~to_:to_string
let parse s = if is_valid s then Some (A s) else None
let of_int i = A (string_of_int i)
let of_float x = of_string (string_of_float x)
let of_bool x = A (string_of_bool x)
