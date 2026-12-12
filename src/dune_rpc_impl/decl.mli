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

module Resolve_program : sig
  type request =
    { context : string
    ; dir : string
    ; prog : string
    }

  type response =
    | Build of string
    | External of string
    | Not_found of string list
    | Not_in_watch_mode
    | Build_failed of Compound_user_error.t list
end

val status : (unit, Status.t) Decl.Request.t
val pkg_enabled : (unit, bool) Decl.Request.t
val simulate_file_watcher_queue_overflow : (unit, Queue_overflow.response) Decl.Request.t
val list_methods : (unit, List_methods.t) Decl.Request.t
val resolve_program : (Resolve_program.request, Resolve_program.response) Decl.Request.t
