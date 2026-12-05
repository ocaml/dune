open Stdune

module Rule : sig
  type t =
    { negated : bool
    ; dir_only : bool
    ; anchored : bool
    ; pattern : string
    }

  val repr : t Repr.t
  val equal : t -> t -> bool
end

module Segment : sig
  type t =
    | Double_star
    | Re of Re.t
end

val parse : string -> (Rule.t * Segment.t list) list
