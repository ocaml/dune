(** Shared s-expressions and RPC declarations for rule plugins. *)

module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

(** Locations are omitted on the wire and decoded as [Stdune.Loc.none]. *)
val sexp : Sexp.t Stdune.Conv.value

(** Locations are preserved on the wire. *)
val ast : Sexp.Ast.t Stdune.Conv.value

module Request : sig
  type t =
    { loc : Loc.t
    ; arguments : Sexp.Ast.t list
    }

  val decode : 'a Sexp.Decoder.t -> t -> 'a
  val sexp : t Stdune.Conv.value
end

val instance_id_env_var : string
val user_error : loc:Loc.t -> string -> _
val user_error_of_exn : exn -> Stdune.User_message.t option
val user_message_to_string : Stdune.User_message.t -> string

val load_rules
  : (Request.t, (Sexp.t list, Stdune.User_message.t) result) Types.Decl.Request.t
