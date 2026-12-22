(** The main logic for the runtime versioning protocol for the Dune RPC. For a
    high-level explanation and rationale, see [doc/dev/rpc-versioning.ml]. *)

open Types

type registered_procedures =
  { requests : (Method.Name.t * Method.Version.t list) list
  ; notifications : (Method.Name.t * Method.Version.t list) list
  }

module Make (Fiber : sig
    type 'a t

    val return : 'a -> 'a t

    module O : sig
      val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    end
  end) : sig
  module Handler : sig
    type 'state t

    val menu : _ t -> Menu.t
    val handle_request : 'state t -> 'state -> Request.t -> Response.t Fiber.t

    val handle_notification
      :  'state t
      -> 'state
      -> Call.t
      -> (unit, Response.Error.t) result Fiber.t

    val prepare_request
      :  'a t
      -> ('req, 'resp) Decl.Caller.Request.t
      -> (('req, 'resp) Decl.Staged.request, Version_error.t) result

    val prepare_notification
      :  'a t
      -> 'payload Decl.Caller.Notification.t
      -> ('payload Decl.Staged.notification, Version_error.t) result

    val prepare_poll
      :  'a t
      -> 'resp Decl.Caller.Poll.t
      -> ('resp Decl.Staged.poll, Version_error.t) result
  end

  module Builder : sig
    type 'state t

    val to_handler : 'state t -> menu:Menu.t -> 'state Handler.t

    type nonrec registered_procedures = registered_procedures =
      { requests : (Method.Name.t * Method.Version.t list) list
      ; notifications : (Method.Name.t * Method.Version.t list) list
      }

    val create : unit -> 'state t
    val copy : 'state t -> 'state t
    val registered_procedures : 'a t -> (Method.Name.t * Method.Version.t list) list
    val registered_procedures_by_kind : 'a t -> registered_procedures

    (** A *declaration* of a procedure is a claim that this side of the session
        is able to *initiate* that procedure. Correspondingly, *implementing* a
        procedure enables you to *receive* that procedure (and probably do
        something in response).

        Attempting to both implement and declare the same method name, or to
        register the same method name as both a request and a notification,
        will raise. *)
    val declare_notification : 'state t -> 'payload Decl.Caller.Notification.t -> unit

    val declare_request : 'state t -> ('req, 'resp) Decl.Caller.Request.t -> unit

    val implement_notification
      :  'state t
      -> 'payload Decl.Callee.Notification.t
      -> ('state -> 'payload -> unit Fiber.t)
      -> unit

    val implement_request
      :  'state t
      -> ('req, 'resp) Decl.Callee.Request.t
      -> ('state -> 'req -> 'resp Fiber.t)
      -> unit

    val implement_request_with_id
      :  'state t
      -> ('req, 'resp) Decl.Callee.Request.t
      -> ('state -> Id.t -> 'req -> 'resp Fiber.t)
      -> unit
  end
end
