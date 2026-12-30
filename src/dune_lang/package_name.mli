open Import
open Dune_util

type t

val repr : t Repr.t
val compare : t -> t -> Ordering.t
val equal : t -> t -> bool
val hash : t -> int

include Comparable_intf.S with type key := t
include Conv.S with type t := t
include Stringlike with type t := t

module Opam_compatible : sig
    (** A variant that enforces opam package name constraints: all characters are
        [[a-zA-Z0-9_+-]] with at least a letter. *)

    include Stringlike

    type package_name

    val to_package_name : t -> package_name
    val description_of_valid_string : _ Pp.t
    val make_valid : string -> string
  end
  with type package_name := t

val description_of_valid_string : _ Pp.t
val make_valid : string -> string
val is_opam_compatible : t -> bool
val file : t -> dir:Path.Source.t -> Path.Source.t
val decode_opam_compatible : t Decoder.t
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
