include module type of struct
  include StdLabels.Bytes
end

(** [index_in_range_unchecked bytes ~pos ~len char] returns the first index of
    [char] between [pos] and [pos + len], excluding the latter, or [-1] if it is
    absent. The range must be within [bytes]. *)
val index_in_range_unchecked : t -> pos:int -> len:int -> char -> int

(** [rindex_in_range_unchecked bytes ~pos ~len char] returns the last index of
    [char] between [pos] and [pos + len], excluding the latter, or [-1] if it is
    absent. The range must be within [bytes]. *)
val rindex_in_range_unchecked : t -> pos:int -> len:int -> char -> int

(** [count_in_range_unchecked bytes ~pos ~len char] counts occurrences of [char]
    between [pos] and [pos + len], excluding the latter. The range must be
    within [bytes]. *)
val count_in_range_unchecked : t -> pos:int -> len:int -> char -> int

(** [index_any3_unchecked bytes ~pos ~len c0 c1 c2] returns the first index in
    \[[pos], [pos + len]) whose byte equals [c0], [c1], or [c2], or [-1] if
    absent. The range must be within [bytes]. *)
val index_any3_unchecked : t -> pos:int -> len:int -> char -> char -> char -> int

(** Fast lookup table of 7-bit ASCII characters for scanning. *)
module Ascii_set : sig
  type t

  val of_predicate : (char -> bool) -> t
end

(** [skip_while_ascii_set_unchecked bytes ~pos ~len set] returns the first index
    in \[[pos], [pos + len]) whose byte is not in [set] (all non-ASCII bytes >=
    128 are excluded), or [pos + len] if all bytes in range are in [set]. *)
val skip_while_ascii_set_unchecked : t -> pos:int -> len:int -> Ascii_set.t -> int

(** [equal_string_unchecked bytes ~pos ~len s] returns [true] iff the slice
    \[[pos], [pos + len]) of [bytes] has the same contents as [s]. The range
    must be within [bytes]. *)
val equal_string_unchecked : t -> pos:int -> len:int -> string -> bool

(** [sub_string_unchecked bytes ~pos ~len] returns a fresh string containing
    the slice \[[pos], [pos + len]) of [bytes]. The range must be within
    [bytes]. *)
val sub_string_unchecked : t -> pos:int -> len:int -> string

(** [trim_sub_string_unchecked bytes ~pos ~len] trims leading and trailing
    ASCII whitespace ([' '], ['\t'], ['\r'], ['\n']) from the slice
    \[[pos], [pos + len]) of [bytes] and returns the remaining slice as a fresh
    string. The range must be within [bytes]. *)
val trim_sub_string_unchecked : t -> pos:int -> len:int -> string

(** [sub_string_if_ascii_set_unchecked bytes ~pos ~len set] returns a fresh
    string containing the slice \[[pos], [pos + len]) of [bytes] if [len > 0]
    and every byte in the slice belongs to [set], or [""] otherwise. *)
val sub_string_if_ascii_set_unchecked : t -> pos:int -> len:int -> Ascii_set.t -> string

(** Open-addressed lookup table mapping byte slices to array indices without
    allocating intermediate strings. *)
module Keyword_table : sig
  type t

  val create : string array -> t

  (** Returns the index in the array passed to [create] matching the slice
      \[[pos], [pos + len]) of [bytes], or [-1] if absent. The range must be
      within [bytes]. *)
  val find_unchecked : t -> bytes -> pos:int -> len:int -> int
end
