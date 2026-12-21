open Import

type t = private
  { name : Package_name.t
  ; dir : Path.Local.t (** In context: see {!Dune_project}. *)
  }

val create : name:Package_name.t -> dir:Path.Local.t -> t
val name : t -> Package_name.t
val hash : t -> int
val to_dyn : t -> Dyn.t
val compare : t -> t -> Ordering.t

include Comparable_intf.S with type key := t
