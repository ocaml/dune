include StdLabels.Bytes

external index_in_range_unchecked
  :  t
  -> pos:int
  -> len:int
  -> char
  -> int
  = "dune_bytes_index_in_range"
[@@noalloc]

external rindex_in_range_unchecked
  :  t
  -> pos:int
  -> len:int
  -> char
  -> int
  = "dune_bytes_rindex_in_range"
[@@noalloc]

external count_in_range_unchecked
  :  t
  -> pos:int
  -> len:int
  -> char
  -> int
  = "dune_bytes_count_in_range"
[@@noalloc]

external index_any3_unchecked
  :  t
  -> pos:int
  -> len:int
  -> char
  -> char
  -> char
  -> int
  = "dune_bytes_index_any3_bytecode" "dune_bytes_index_any3"
[@@noalloc]

module Ascii_set = struct
  type t = string

  let of_predicate f =
    Stdlib.String.init 256 (fun i ->
      if i < 128 && f (Char.unsafe_chr i) then '\001' else '\000')
  ;;
end

external skip_while_ascii_set_unchecked
  :  t
  -> pos:int
  -> len:int
  -> Ascii_set.t
  -> int
  = "dune_bytes_skip_while_ascii_set"
[@@noalloc]

external equal_string_unchecked
  :  t
  -> pos:int
  -> len:int
  -> string
  -> bool
  = "dune_bytes_equal_string"
[@@noalloc]

external sub_string_unchecked
  :  t
  -> pos:int
  -> len:int
  -> string
  = "dune_bytes_sub_string"

external trim_sub_string_unchecked
  :  t
  -> pos:int
  -> len:int
  -> string
  = "dune_bytes_trim_sub_string"

external sub_string_if_ascii_set_unchecked
  :  t
  -> pos:int
  -> len:int
  -> Ascii_set.t
  -> string
  = "dune_bytes_sub_string_if_ascii_set"

module Keyword_table = struct
  type t =
    { mask : int
    ; names : string array
    ; slots : int array
    }

  let[@inline] hash_slice (buf : bytes) pos len =
    if len = 0
    then 0
    else (
      let c0 = Char.code (unsafe_get buf pos) in
      let c1 = Char.code (unsafe_get buf (pos + (len lsr 2))) in
      let cm = Char.code (unsafe_get buf (pos + (len lsr 1))) in
      let cl = Char.code (unsafe_get buf (pos + len - 1)) in
      let h = len * 65599 lxor (c0 * 1021) lxor (c1 * 257) lxor (cm * 33) lxor cl in
      h lxor (h lsr 7) lxor (h lsr 13))
  ;;

  let create (names : string array) : t =
    let n = Stdlib.Array.length names in
    let rec pow2 cap = if cap >= n * 4 then cap else pow2 (cap * 2) in
    let cap = pow2 16 in
    let mask = cap - 1 in
    let slots = Stdlib.Array.make cap (-1) in
    for i = 0 to n - 1 do
      let k = Stdlib.Array.unsafe_get names i in
      let idx =
        ref (hash_slice (unsafe_of_string k) 0 (Stdlib.String.length k) land mask)
      in
      while slots.(!idx) <> -1 do
        idx := (!idx + 1) land mask
      done;
      slots.(!idx) <- i
    done;
    { mask; names; slots }
  ;;

  let rec probe names slots mask (buf : bytes) pos len idx =
    let v = Stdlib.Array.unsafe_get slots idx in
    if v < 0
    then -1
    else (
      let k = Stdlib.Array.unsafe_get names v in
      if Stdlib.String.length k = len && equal_string_unchecked buf ~pos ~len k
      then v
      else probe names slots mask buf pos len ((idx + 1) land mask))
  ;;

  let[@inline] find_unchecked (t : t) (buf : bytes) ~pos ~len =
    probe t.names t.slots t.mask buf pos len (hash_slice buf pos len land t.mask)
  ;;
end
