open Import

module Cm_kind : sig
  type t =
    | Cmi
    | Cmj

  val compare : t -> t -> Ordering.t
  val source : t -> Ocaml.Ml_kind.t
  val ext : t -> Filename.Extension.t
  val repr : t Repr.t
  val to_dyn : t -> Dyn.t

  module Map : sig
    type 'a t =
      { cmi : 'a
      ; cmj : 'a
      }

    val make_all : 'a -> 'a t
  end
end

module Source : sig
  val extension_prefix : string
end

val syntax : Syntax.t
