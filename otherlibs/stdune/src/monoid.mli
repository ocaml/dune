(** Monoids. *)
module type Basic = Monoid_intf.Basic

module type S = Monoid_intf.S

(** This functor extends the basic definition of a monoid by adding a convenient
    operator synonym [( @ ) = combine], as well as derived functions [reduce]
    and [map_reduce]. *)
module Make (M : Basic) : S with type t := M.t

(** The list monoid with [empty = []] and [combine = ( @ )]. *)
module List (M : sig
    type t
  end) : S with type t = M.t list

(** The list monoid with [empty = []] and [combine = ( @ )]. *)
module Appendable_list (M : sig
    type t
  end) : S with type t = M.t Appendable_list.t

(** The trivial monoid with [empty = ()] and [combine () () = ()]. *)
module Unit : S with type t = Unit.t

(** The union monoid with [empty = M.empty] and [combine = M.union]. *)
module Union (M : sig
    type t

    val empty : t
    val union : t -> t -> t
  end) : S with type t = M.t

(** The product of monoids where pairs are combined component-wise. *)
module Product (A : Basic) (B : Basic) : S with type t = A.t * B.t
