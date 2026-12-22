(** Shared s-expressions and RPC declarations for rule plugins. *)

module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

(** Locations are omitted on the wire and decoded as [Stdune.Loc.none]. *)
val sexp : Sexp.t Stdune.Conv.value

(** Locations are preserved on the wire. *)
val ast : Sexp.Ast.t Stdune.Conv.value

module Invocation_id : sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val repr : t Stdune.Repr.t
  val to_dyn : t -> Dyn.t
  val sexp : t Stdune.Conv.value
end

module Request : sig
  type t =
    { id : Invocation_id.t
    ; loc : Loc.t
    ; arguments : Sexp.Ast.t list
    }

  val decode : 'a Sexp.Decoder.t -> loc:Loc.t -> Sexp.Ast.t list -> 'a
  val sexp : t Stdune.Conv.value
end

module Query : sig
  type t =
    | Directory
    | Profile

  val sexp : t Stdune.Conv.value

  module Response : sig
    type t =
      | Directory of string
      | Profile of string

    val sexp : t Stdune.Conv.value
  end

  module Request : sig
    type query := t

    type t =
      { id : Invocation_id.t
      ; queries : query list
      }

    val sexp : t Stdune.Conv.value
  end
end

val instance_id_env_var : string
val user_error : loc:Loc.t -> string -> _
val user_error_of_exn : exn -> Stdune.User_message.t option
val user_message_to_string : Stdune.User_message.t -> string

val load_rules
  : (Request.t, (Sexp.t list, Stdune.User_message.t) result) Types.Decl.Request.t

val query : (Query.Request.t, Query.Response.t list) Types.Decl.Request.t
