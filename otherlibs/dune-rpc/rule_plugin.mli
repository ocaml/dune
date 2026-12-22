(** Shared s-expressions and RPC declarations for rule plugins. *)

module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

(** Locations are omitted on the wire and decoded as [Stdune.Loc.none]. *)
val sexp : Sexp.t Stdune.Conv.value

val instance_id_env_var : string
val user_error_of_exn : exn -> Stdune.User_message.t option
val user_message_to_string : Stdune.User_message.t -> string
val load_rules : (Sexp.t list, Sexp.t list) Types.Decl.Request.t
