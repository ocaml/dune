module type Basic = Monoid_intf.Basic
module type S = Monoid_intf.S

module Make (M : Basic) = struct
  include M

  module O = struct
    let ( @ ) = combine
  end

  let reduce = List.fold_left ~init:empty ~f:combine
  let map_reduce ~f = List.fold_left ~init:empty ~f:(fun acc a -> combine acc (f a))
end

module List (M : sig
    type t
  end) =
Make (struct
    type t = M.t list

    let empty = []
    let combine = ( @ )
  end)

module Appendable_list (M : sig
    type t
  end) =
Make (struct
    type t = M.t Appendable_list.t

    let empty = Appendable_list.empty
    let combine = Appendable_list.( @ )
  end)

module Unit = Make (struct
    include Unit

    let empty = ()
    let combine () () = ()
  end)

module type Union = sig
  type t

  val empty : t
  val union : t -> t -> t
end

module Union (M : Union) = Make (struct
    include M

    let combine = union
  end)

module Product (A : Basic) (B : Basic) = Make (struct
    type t = A.t * B.t

    let empty = A.empty, B.empty
    let combine (a1, b1) (a2, b2) = A.combine a1 a2, B.combine b1 b2
  end)
