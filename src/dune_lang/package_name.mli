open Import
open Dune_util

type t

val repr : t Repr.t
val compare : t -> t -> Ordering.t
val equal : t -> t -> bool
val hash : t -> int
val digest_feed : t Dune_digest.Feed.t

include Comparable_intf.S with type key := t
include Conv.S with type t := t
include Stringlike with type t := t

val description_of_valid_string : _ Pp.t
val make_valid : string -> string
val file : t -> dir:Path.Source.t -> Path.Source.t
val opam_fn : t -> Filename.t
val of_opam_file_basename : loc:Loc.t -> Filename.t -> (t, User_message.t) result option

(** A set of package names, or every package. Lookups are narrowed to a
    [Selection]; [All] means no narrowing applies. The names may belong to
    packages of any kind - workspace, lock directory or installed. *)
module Selection : sig
  type t =
    | Only of Set.t
    | All

  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
  val hash : t -> int
end

module Table : Hashtbl.S with type key = t
