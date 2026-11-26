open Import

(** Invariants: - Named s -> s <> "" and s does not contain '.' or '/' -
    Anonymous p -> p is a local path in the source tree *)
type t

val to_dyn : t -> Dyn.t
val equal : t -> t -> bool
val compare : t -> t -> Ordering.t
val repr : t Repr.t

(** Convert to a string that is suitable for human readable messages *)
val to_string_hum : t -> string

module Infix : Comparator.OPS with type t = t
module Map : Map.S with type key = t

(** The project's root, in context: see {!Dune_project}. *)
val anonymous : Path.Local.t -> t

val named : Loc.t -> string -> t
val encode : t Encoder.t
val decode : t Decoder.t
val name : t -> string option
