open Import
open Dune_rpc

(** Internal RPC requests *)

module Status : sig
  module Menu : sig
    type t =
      | Uninitialized
      | Menu of (Method.Name.t * int) list

    val sexp : (t, Conv.values) Conv.t
  end

  type t = { clients : (Id.t * Menu.t) list }

  val sexp : (t, Conv.values) Conv.t
end

module Queue_overflow : sig
  type response =
    | Ok
    | Not_in_watch_mode
    | Build_failed
end

module List_methods : sig
  type t =
    { requests : (Method.Name.t * Method.Version.t list) list
    ; notifications : (Method.Name.t * Method.Version.t list) list
    }

  val sexp : (t, Conv.values) Conv.t
end

val status : (unit, Status.t) Decl.Both.Request.t
val pkg_enabled : (unit, bool) Decl.Both.Request.t

val simulate_file_watcher_queue_overflow
  : (unit, Queue_overflow.response) Decl.Both.Request.t

val list_methods : (unit, List_methods.t) Decl.Both.Request.t
