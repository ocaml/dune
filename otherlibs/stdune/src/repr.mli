type _ t = private
  | Unit : unit t
  | Bool : bool t
  | Int : int t
  | Int32 : int32 t
  | Int64 : int64 t
  | Nativeint : nativeint t
  | String : string t
  | Bytes : bytes t
  | Char : char t
  | Float : float t
  | Option : 'a t -> 'a option t
  | List : 'a t -> 'a list t
  | Array : 'a t -> 'a array t
  | Pair : 'a t * 'b t -> ('a * 'b) t
  | Triple : 'a t * 'b t * 'c t -> ('a * 'b * 'c) t
  | Quadruple : 'a t * 'b t * 'c t * 'd t -> ('a * 'b * 'c * 'd) t
  | Fix : 'a t Lazy.t -> 'a t
  | Record : string * 'a field list -> 'a t
  | Variant : string * 'a case list -> 'a t
  | View :
      { repr : 'b t
      ; to_ : 'a -> 'b
      }
      -> 'a t
  | Abstract : { to_dyn : 'a -> Dyn.t } -> 'a t

and 'a field = private
  | Field :
      { name : string
      ; repr : 'b t
      ; get : 'a -> 'b
      ; mutable_ : bool
      }
      -> 'a field

and 'a case = private
  | Case0 :
      { tag : string
      ; test : 'a -> bool
      }
      -> 'a case
  | Case1 :
      { tag : string
      ; repr : 'b t
      ; proj : 'a -> 'b option
      }
      -> 'a case

type 'a repr = 'a t

module type S = sig
  type t

  val repr : t repr
end

module type S1 = sig
  type 'a t

  val repr : 'a repr -> 'a t repr
end

module type S2 = sig
  type ('a, 'b) t

  val repr : 'a repr -> 'b repr -> ('a, 'b) t repr
end

module type Poly = sig
  type t

  val hash : t -> int
  val equal : t -> t -> bool
  val compare : t -> t -> Ordering.t
end

module T3 : sig
  type ('a, 'b, 'c) t = 'a * 'b * 'c

  val repr : 'a repr -> 'b repr -> 'c repr -> ('a, 'b, 'c) t repr
end

module T4 : sig
  type ('a, 'b, 'c, 'd) t = 'a * 'b * 'c * 'd

  val repr : 'a repr -> 'b repr -> 'c repr -> 'd repr -> ('a, 'b, 'c, 'd) t repr
end

val to_dyn : 'a repr -> 'a -> Dyn.t
val unit : unit t
val bool : bool t
val int : int t
val int32 : int32 t
val int64 : int64 t
val nativeint : nativeint t
val string : string t
val bytes : bytes t
val char : char t
val float : float t
val option : 'a t -> 'a option t
val list : 'a t -> 'a list t
val array : 'a t -> 'a array t
val ref : 'a t -> 'a ref t
val pair : 'a t -> 'b t -> ('a * 'b) t
val triple : 'a t -> 'b t -> 'c t -> ('a * 'b * 'c) t
val fix : ('a t -> 'a t) -> 'a t
val view : 'b t -> to_:('a -> 'b) -> 'a t
val field : string -> 'b t -> get:('a -> 'b) -> 'a field

(** Like {!field}, for mutable record fields. Rejected by {!Poly}. *)
val mutable_field : string -> 'b t -> get:('a -> 'b) -> 'a field

val record : string -> 'a field list -> 'a t
val case : string -> 'b t -> proj:('a -> 'b option) -> 'a case
val case0 : string -> test:('a -> bool) -> 'a case
val variant : string -> 'a case list -> 'a t
val abstract : ('a -> Dyn.t) -> 'a t

module Enum : sig
    type 'a repr
    type 'a t

    (** The type [a] must admit polymorphic equality *)
    val make : string -> (string * 'a) list -> 'a t

    val repr : 'a t -> 'a repr
    val of_string : 'a t -> string -> 'a option
    val to_string : 'a t -> 'a -> string
  end
  with type 'a repr := 'a t

(** Derive polymorphic [hash], [equal], and [compare] for [T.t].

    [T.t] must be immutable, and [T.repr] must completely and faithfully
    describe every field and constructor of [T.t], using {!mutable_field} for
    mutable record fields. Instantiating this functor validates [T.repr] and
    raises [Code_error.E] if it encounters [float], [bytes], [array],
    [mutable_field], [view], or [abstract]. Validation only inspects what is
    declared in [T.repr] and cannot detect omitted fields, unmarked mutable
    fields, or mutable state accessed inside a [~get] or [~proj] function. *)
module Poly (T : S) : Poly with type t := T.t

module Make (T : S) : sig
  val to_dyn : T.t -> Dyn.t
end

module Make1 (T : S1) : sig
  val to_dyn : ('a -> Dyn.t) -> 'a T.t -> Dyn.t
end

module Make2 (T : S2) : sig
  val to_dyn : ('a -> Dyn.t) -> ('b -> Dyn.t) -> ('a, 'b) T.t -> Dyn.t
end
