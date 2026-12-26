(* Because other the syntax s.[x] causes trouble *)
module String = Stdlib.String

module Make_prefix_suffix (X : sig
    val starts_with : prefix:string -> string -> bool
    val ends_with : suffix:string -> string -> bool
  end) =
struct
  let length = String.length
  let sub = StringLabels.sub
  let starts_with = X.starts_with
  let ends_with = X.ends_with

  let drop_prefix ~prefix s =
    if starts_with ~prefix s
    then
      if length s = length prefix
      then Some ""
      else Some (sub s ~pos:(length prefix) ~len:(length s - length prefix))
    else None
  ;;

  let drop_prefix_if_exists s ~prefix =
    match drop_prefix s ~prefix with
    | None -> s
    | Some s -> s
  ;;

  let drop_suffix ~suffix s =
    if ends_with ~suffix s
    then
      if length s = length suffix
      then Some ""
      else Some (sub s ~pos:0 ~len:(length s - length suffix))
    else None
  ;;

  let drop_suffix_if_exists s ~suffix =
    match drop_suffix s ~suffix with
    | None -> s
    | Some s -> s
  ;;
end

module Case_sensitive = Make_prefix_suffix (struct
    let starts_with ~prefix s =
      let len = String.length s in
      let prefix_len = String.length prefix in
      len >= prefix_len
      && Bytes.equal_string_unchecked
           (Bytes.unsafe_of_string s)
           ~pos:0
           ~len:prefix_len
           prefix
    ;;

    let ends_with ~suffix s =
      let len = String.length s in
      let suffix_len = String.length suffix in
      len >= suffix_len
      && Bytes.equal_string_unchecked
           (Bytes.unsafe_of_string s)
           ~pos:(len - suffix_len)
           ~len:suffix_len
           suffix
    ;;
  end)

include Case_sensitive

module Caseless = Make_prefix_suffix (struct
    let rec check_prefix s ~prefix len i =
      i = len
      || (Char.lowercase_ascii (String.unsafe_get s i)
          = Char.lowercase_ascii (String.unsafe_get prefix i)
          && check_prefix s ~prefix len (i + 1))
    ;;

    let rec check_suffix s ~suffix suffix_len offset i =
      i = suffix_len
      || (Char.lowercase_ascii (String.unsafe_get s (offset + i))
          = Char.lowercase_ascii (String.unsafe_get suffix i)
          && check_suffix s ~suffix suffix_len offset (i + 1))
    ;;

    let starts_with ~prefix s =
      let len = String.length s in
      let prefix_len = String.length prefix in
      len >= prefix_len && check_prefix s ~prefix prefix_len 0
    ;;

    let ends_with ~suffix s =
      let len = String.length s in
      let suffix_len = String.length suffix in
      len >= suffix_len && check_suffix s ~suffix suffix_len (len - suffix_len) 0
    ;;
  end)

include Stdlib.StringLabels

external index_from_unchecked : t -> int -> char -> int = "dune_string_index_from"
[@@noalloc]

external rindex_from_unchecked : t -> int -> char -> int = "dune_string_rindex_from"
[@@noalloc]

let index_from s i c =
  let length = length s in
  if i < 0 || i > length then invalid_arg "String.index_from_opt / Bytes.index_from_opt";
  if i = length
  then None
  else (
    match index_from_unchecked s i c with
    | -1 -> None
    | index -> Some index)
;;

let index_from_opt = index_from
let index s c = index_from s 0 c
let index_opt = index

let contains_from s i c =
  let length = length s in
  if i < 0 || i > length then invalid_arg "String.contains_from / Bytes.contains_from";
  i < length && index_from_unchecked s i c <> -1
;;

let contains s c =
  let length = length s in
  length > 0 && index_from_unchecked s 0 c <> -1
;;

(* [StringLabels] shadows these implementations with versions that allocate a
   local recursive closure on each call. *)
let starts_with = Case_sensitive.starts_with
let ends_with = Case_sensitive.ends_with
let repr = Repr.string
let compare a b = Ordering.of_int (String.compare a b)

module T = struct
  type t = StringLabels.t

  let repr = repr
  let compare = compare
  let equal (x : t) (y : t) = x = y
  let hash (s : t) = Poly.hash s
  let to_dyn = Repr.to_dyn repr
end

let compare = T.compare
let to_dyn = T.to_dyn
let equal = T.equal
let hash = Poly.hash
let capitalize = capitalize_ascii
let uncapitalize = uncapitalize_ascii
let uppercase = uppercase_ascii
let lowercase = lowercase_ascii
let rindex = rindex_opt
let rindex_from s i c = rindex_from_opt s i c
let break s ~pos = sub s ~pos:0 ~len:pos, sub s ~pos ~len:(length s - pos)
let is_empty s = length s = 0

let append_with_char x ~sep y =
  let len_x = length x in
  let len_y = length y in
  let result = Bytes.create (len_x + 1 + len_y) in
  Bytes.unsafe_blit_string ~src:x ~src_pos:0 ~dst:result ~dst_pos:0 ~len:len_x;
  Bytes.unsafe_set result len_x sep;
  Bytes.unsafe_blit_string ~src:y ~src_pos:0 ~dst:result ~dst_pos:(len_x + 1) ~len:len_y;
  Bytes.unsafe_to_string result
;;

let extract_words s ~is_word_char =
  let rec skip_blanks i =
    if i = length s
    then []
    else if is_word_char s.[i]
    then parse_word i (i + 1)
    else skip_blanks (i + 1)
  and parse_word i j =
    if j = length s
    then [ sub s ~pos:i ~len:(j - i) ]
    else if is_word_char s.[j]
    then parse_word i (j + 1)
    else sub s ~pos:i ~len:(j - i) :: skip_blanks (j + 1)
  in
  skip_blanks 0
;;

let extract_comma_space_separated_words s =
  extract_words s ~is_word_char:(function
    | ',' | ' ' | '\t' | '\n' -> false
    | _ -> true)
;;

let extract_blank_separated_words s =
  extract_words s ~is_word_char:(function
    | ' ' | '\t' -> false
    | _ -> true)
;;

let lsplit2 s ~on =
  match index s on with
  | None -> None
  | Some i -> Some (sub s ~pos:0 ~len:i, sub s ~pos:(i + 1) ~len:(length s - i - 1))
;;

let lsplit2_exn s ~on =
  match lsplit2 s ~on with
  | Some s -> s
  | None -> Code_error.raise "lsplit2_exn" [ "s", String s; "on", Char on ]
;;

let rsplit2 s ~on =
  match rindex s on with
  | None -> None
  | Some i -> Some (sub s ~pos:0 ~len:i, sub s ~pos:(i + 1) ~len:(length s - i - 1))
;;

include String_split

let split_on_char ~sep s = split s ~on:sep

let escape_only c s =
  let len = length s in
  let n = Bytes.count_in_range_unchecked (Bytes.unsafe_of_string s) ~pos:0 ~len c in
  if n = 0
  then s
  else (
    let b = Bytes.create (len + n) in
    let pos = ref 0 in
    for i = 0 to len - 1 do
      let ch = unsafe_get s i in
      if ch = c
      then (
        Bytes.unsafe_set b !pos '\\';
        incr pos);
      Bytes.unsafe_set b !pos ch;
      incr pos
    done;
    Bytes.unsafe_to_string b)
;;

let longest_map l ~f = List.fold_left l ~init:0 ~f:(fun acc x -> max acc (length (f x)))
let longest l = longest_map l ~f:Fun.id

let longest_prefix = function
  | [] -> ""
  | [ x ] -> x
  | x :: xs ->
    let rec loop len i =
      if
        i < len
        && List.for_all xs ~f:(fun s -> String.unsafe_get s i = String.unsafe_get x i)
      then loop len (i + 1)
      else i
    in
    let len = List.fold_left ~init:(length x) ~f:(fun acc x -> min acc (length x)) xs in
    sub ~pos:0 x ~len:(loop len 0)
;;

let quoted = Printf.sprintf "%S"

let maybe_quoted s =
  let escaped = escaped s in
  if (s == escaped || s = escaped) && not (contains s ' ') then s else quoted s
;;

include Comparable.Make (T)
module Table = Hashtbl.Make (T)
module Array0 = Array
module Array = Array0.Sorted.Make (T)

let enumerate_gen s =
  let s = " " ^ s ^ " " in
  let rec loop = function
    | [] -> []
    | [ x ] -> [ x ]
    | [ x; y ] -> [ x; s; y ]
    | x :: l -> x :: ", " :: loop l
  in
  fun l -> concat (loop l) ~sep:""
;;

let enumerate_and = enumerate_gen "and"
let enumerate_or = enumerate_gen "or"

let enumerate_one_of = function
  | [ x ] -> x
  | s -> "One of " ^ enumerate_or s
;;

let[@inline always] take s len =
  let length = length s in
  if len >= length then s else sub s ~pos:0 ~len
;;

let drop s n =
  let len = length s in
  let pos = if n < len then n else len in
  sub s ~pos ~len:(len - pos)
;;

let split_n s n =
  let len = length s in
  let n = if n < len then n else len in
  sub s ~pos:0 ~len:n, sub s ~pos:n ~len:(len - n)
;;

let findi =
  let rec loop s len ~f i =
    if i >= len
    then None
    else if f (String.unsafe_get s i)
    then Some i
    else loop s len ~f (i + 1)
  in
  fun s ~f -> loop s (String.length s) ~f 0
;;

let rfindi =
  let rec loop s ~f i =
    if i < 0 then None else if f (String.unsafe_get s i) then Some i else loop s ~f (i - 1)
  in
  fun s ~f -> loop s ~f (String.length s - 1)
;;

let need_quoting s =
  let len = String.length s in
  len = 0
  ||
  let rec loop i =
    if i = len
    then false
    else (
      match String.unsafe_get s i with
      | ' ' | '\"' | '(' | ')' | '{' | '}' | ';' | '#' -> true
      | _ -> loop (i + 1))
  in
  loop 0
;;

let quote_for_shell s = if need_quoting s then Stdlib.Filename.quote s else s

let quote_list_for_shell = function
  | [] -> ""
  | prog :: args ->
    let prog =
      if Sys.win32 && contains prog '/'
      then
        map
          ~f:(function
            | '/' -> '\\'
            | c -> c)
          prog
      else prog
    in
    quote_for_shell prog :: List.map ~f:quote_for_shell args |> concat ~sep:" "
;;

let of_list chars =
  let s = Bytes.make (List.length chars) '0' in
  List.iteri chars ~f:(fun i c -> Bytes.set s i c);
  Bytes.to_string s
;;

let filter_map t ~f =
  (* TODO more efficient implementation *)
  to_seq t |> Seq.filter_map ~f |> of_seq
;;

let drop_prefix_and_suffix t ~prefix ~suffix =
  let p_len = String.length prefix in
  let s_len = String.length suffix in
  let t_len = String.length t in
  let p_s_len = p_len + s_len in
  if p_s_len <= t_len && starts_with ~prefix t && ends_with ~suffix t
  then Some (sub t ~pos:p_len ~len:(t_len - p_s_len))
  else None
;;

let contains_double_underscore =
  let rec aux s len i =
    if i > len - 2
    then false
    else if String.unsafe_get s i = '_' && String.unsafe_get s (i + 1) = '_'
    then true
    else aux s len (i + 1)
  in
  fun s -> aux s (String.length s) 0
;;

let last s =
  let len = length s in
  if len > 0 then Some (String.unsafe_get s (len - 1)) else None
;;

let replace_char s ~from ~to_ =
  String.map (fun c -> if Char.equal c from then to_ else c) s
;;

let concat_map ~sep l ~f =
  match l with
  | [] -> ""
  | [ x ] -> f x
  | [ x; y ] ->
    let sx = f x in
    let sy = f y in
    let lx = String.length sx in
    let lsep = String.length sep in
    let ly = String.length sy in
    let b = Bytes.create (lx + lsep + ly) in
    Stdlib.Bytes.blit_string sx 0 b 0 lx;
    Stdlib.Bytes.blit_string sep 0 b lx lsep;
    Stdlib.Bytes.blit_string sy 0 b (lx + lsep) ly;
    Bytes.unsafe_to_string b
  | _ -> concat ~sep (List.map l ~f)
;;

let to_string x = x
