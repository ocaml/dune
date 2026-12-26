(** Composable RPC procedure declarations for Dune RPC.

    The combinator design is inspired by Jane Street's [babel] library: wire
    procedure definitions are decoupled from client/server model types, and
    older versions are adapted via incremental transformation pipelines.

    - {!Spec} defines immutable single-version wire descriptors (method name,
      version, and [Conv] codecs).
    - {!Callee} composes multiple wire versions (or even different method names)
      into a single receiving endpoint via incremental [map_req]/[map_resp]
      pipelines.
    - {!Caller} composes multiple wire versions in decreasing order of
      preference for initiating RPCs against a negotiated {!Menu.t}.
    - {!Both} builds symmetric client+server pipelines that project to {!Caller}
      and {!Callee} values.
    - {!check_request_compatibility}, {!check_notification_compatibility}, and
      {!check_poll_compatibility} statically test wire compatibility and shape
      agreement between callers and callees. *)

open Import
open Types

module Staged : sig
  type decode_error =
    | Wire of Response.Error.t
    | Conversion of Response.Error.t

  type ('req, 'resp) request =
    { encode_req : 'req -> Call.t
    ; decode_resp : Csexp.t -> ('resp, decode_error) result
    }

  type 'payload notification = { encode : 'payload -> Call.t }

  type 'resp poll =
    { poll : (Id.t, 'resp option) request
    ; cancel : Id.t notification
    }
end

module Description : sig
  type t =
    { method_ : Method.Name.t
    ; version : Method.Version.t
    }

  val repr : t Repr.t
  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
  val compare : t -> t -> Ordering.t

  module Map : Stdune.Map.S with type key = t
end

module Shape : sig
  type t =
    | Request of
        { req : Sexp.t
        ; resp : Sexp.t
        }
    | Notification of { payload : Sexp.t }

  val repr : t Repr.t
  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
end

module Spec : sig
  module Request : sig
    type ('req, 'resp) t

    val create
      :  method_:Method.Name.t
      -> version:Method.Version.t
      -> req:'req Conv.value
      -> resp:'resp Conv.value
      -> ('req, 'resp) t

    val description : (_, _) t -> Description.t
    val shape : (_, _) t -> Shape.t
  end

  module Notification : sig
    type 'payload t

    val create
      :  method_:Method.Name.t
      -> version:Method.Version.t
      -> payload:'payload Conv.value
      -> 'payload t

    val description : _ t -> Description.t
    val shape : _ t -> Shape.t
  end
end

module Callee : sig
  module Request : sig
    type ('req, 'resp) t

    val singleton : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t
    val add : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t -> ('req, 'resp) t
    val of_list : ('req, 'resp) t list -> ('req, 'resp) t

    (** Transform incoming requests after deserialization (wire -> model). *)
    val map_req : ('req1, 'resp) t -> f:('req1 -> 'req2) -> ('req2, 'resp) t

    (** Transform outgoing responses before serialization (model -> wire). *)
    val map_resp : ('req, 'resp1) t -> f:('resp2 -> 'resp1) -> ('req, 'resp2) t

    (** Like {!map_req}, allowing a conversion failure to return an RPC error. *)
    val map_req_result
      :  ('req1, 'resp) t
      -> f:('req1 -> ('req2, Response.Error.t) result)
      -> ('req2, 'resp) t

    (** Like {!map_resp}, allowing a conversion failure to return an RPC error. *)
    val map_resp_result
      :  ('req, 'resp1) t
      -> f:('resp2 -> ('resp1, Response.Error.t) result)
      -> ('req, 'resp2) t

    val shapes : (_, _) t -> ((Description.t * Shape.t) list, Description.t list) result
    val shapes_exn : (_, _) t -> (Description.t * Shape.t) list

    type ('req, 'resp) handler =
      { decode_req : Csexp.t -> ('req, Response.Error.t) result
      ; encode_resp : 'resp -> (Csexp.t, Response.Error.t) result
      }

    val handlers_exn : ('req, 'resp) t -> (Description.t * ('req, 'resp) handler) list
  end

  module Notification : sig
    type 'payload t

    val singleton : 'payload Spec.Notification.t -> 'payload t
    val add : 'payload Spec.Notification.t -> 'payload t -> 'payload t
    val of_list : 'payload t list -> 'payload t
    val map_payload : 'a t -> f:('a -> 'b) -> 'b t
    val shapes : _ t -> ((Description.t * Shape.t) list, Description.t list) result
    val shapes_exn : _ t -> (Description.t * Shape.t) list

    val handlers_exn
      :  'payload t
      -> (Description.t * (Csexp.t -> ('payload, Response.Error.t) result)) list
  end

  module Poll : sig
    type 'a t

    val make : poll:(Id.t, 'a option) Request.t -> cancel:Id.t Notification.t -> 'a t
    val singleton : name:string -> version:Method.Version.t -> resp:'a Conv.value -> 'a t

    val add
      :  'a t
      -> name:string
      -> version:Method.Version.t
      -> resp:'a Conv.value
      -> 'a t

    val map_resp : 'a t -> f:('b -> 'a) -> 'b t
    val poll : 'a t -> (Id.t, 'a option) Request.t
    val cancel : 'a t -> Id.t Notification.t
  end
end

module Caller : sig
  module Request : sig
    type ('req, 'resp) t

    val singleton : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t

    (** Add support for another RPC spec. Across distinct method names, the
        newly added spec is preferred over previously added ones; within the
        same method name, {!Menu.select_common} negotiates the highest common
        version. *)
    val add : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t -> ('req, 'resp) t

    val of_list_decreasing_preference : ('req, 'resp) t Nonempty_list.t -> ('req, 'resp) t

    (** Transform outgoing requests before serialization (model -> wire). *)
    val map_req : ('req1, 'resp) t -> f:('req2 -> 'req1) -> ('req2, 'resp) t

    (** Transform incoming responses after deserialization (wire -> model). *)
    val map_resp : ('req, 'resp1) t -> f:('resp1 -> 'resp2) -> ('req, 'resp2) t

    (** Like {!map_resp}, allowing conversion failures to produce an RPC error. *)
    val map_resp_result
      :  ('req, 'resp1) t
      -> f:('resp1 -> ('resp2, Response.Error.t) result)
      -> ('req, 'resp2) t

    val descriptions : (_, _) t -> Description.t Nonempty_list.t
    val shapes : (_, _) t -> (Description.t * Shape.t) Nonempty_list.t

    val prepare
      :  ('req, 'resp) t
      -> Menu.t
      -> (('req, 'resp) Staged.request, Version_error.t) result
  end

  module Notification : sig
    type 'payload t

    val singleton : 'payload Spec.Notification.t -> 'payload t
    val add : 'payload Spec.Notification.t -> 'payload t -> 'payload t
    val map_payload : 'a t -> f:('b -> 'a) -> 'b t
    val descriptions : _ t -> Description.t Nonempty_list.t
    val shapes : _ t -> (Description.t * Shape.t) Nonempty_list.t
    val prepare : 'a t -> Menu.t -> ('a Staged.notification, Version_error.t) result
  end

  module Poll : sig
    type 'a t

    val make : poll:(Id.t, 'a option) Request.t -> cancel:Id.t Notification.t -> 'a t
    val singleton : name:string -> version:Method.Version.t -> resp:'a Conv.value -> 'a t

    val add
      :  'a t
      -> name:string
      -> version:Method.Version.t
      -> resp:'a Conv.value
      -> 'a t

    val map_resp : 'a t -> f:('a -> 'b) -> 'b t
    val poll : 'a t -> (Id.t, 'a option) Request.t
    val cancel : 'a t -> Id.t Notification.t

    val prepare
      :  'a t
      -> poll_menu:Menu.t
      -> cancel_menu:Menu.t
      -> ('a Staged.poll, Version_error.t) result
  end
end

module Both : sig
  module Request : sig
    type ('req, 'resp) t

    val singleton : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t
    val add : ('req, 'resp) Spec.Request.t -> ('req, 'resp) t -> ('req, 'resp) t

    val map_req
      :  ('req1, 'resp) t
      -> upgrade:('req1 -> 'req2)
      -> downgrade:('req2 -> 'req1)
      -> ('req2, 'resp) t

    val map_resp
      :  ('req, 'resp1) t
      -> upgrade:('resp1 -> 'resp2)
      -> downgrade:('resp2 -> 'resp1)
      -> ('req, 'resp2) t

    val caller : ('req, 'resp) t -> ('req, 'resp) Caller.Request.t
    val callee : ('req, 'resp) t -> ('req, 'resp) Callee.Request.t
  end

  module Notification : sig
    type 'payload t

    val singleton : 'payload Spec.Notification.t -> 'payload t
    val add : 'payload Spec.Notification.t -> 'payload t -> 'payload t
    val map_payload : 'a t -> upgrade:('a -> 'b) -> downgrade:('b -> 'a) -> 'b t
    val caller : 'a t -> 'a Caller.Notification.t
    val callee : 'a t -> 'a Callee.Notification.t
  end

  module Poll : sig
    type 'a t

    val singleton : name:string -> version:Method.Version.t -> resp:'a Conv.value -> 'a t

    val add
      :  'a t
      -> name:string
      -> version:Method.Version.t
      -> resp:'a Conv.value
      -> 'a t

    val map_resp : 'a t -> upgrade:('a -> 'b) -> downgrade:('b -> 'a) -> 'b t
    val caller : 'a t -> 'a Caller.Poll.t
    val callee : 'a t -> 'a Callee.Poll.t
    val poll : 'a t -> (Id.t, 'a option) Request.t
    val cancel : 'a t -> Id.t Notification.t
  end
end

module Compatibility_error : sig
  type t =
    | Duplicate_callee_rpcs of Description.t list
    | Conflicting_caller_shapes of
        { description : Description.t
        ; shape1 : Shape.t
        ; shape2 : Shape.t
        }
    | No_common_rpc of
        { caller : Description.t list
        ; callee : Description.t list
        }
    | Shape_mismatch of
        { description : Description.t
        ; caller_shape : Shape.t
        ; callee_shape : Shape.t
        }

  val repr : t Repr.t
  val to_dyn : t -> Dyn.t
end

val check_request_compatibility
  :  caller:(_, _) Caller.Request.t
  -> callee:(_, _) Callee.Request.t
  -> (Description.t, Compatibility_error.t) result

val check_notification_compatibility
  :  caller:_ Caller.Notification.t
  -> callee:_ Callee.Notification.t
  -> (Description.t, Compatibility_error.t) result

val check_poll_compatibility
  :  caller:_ Caller.Poll.t
  -> callee:_ Callee.Poll.t
  -> (Description.t * Description.t, Compatibility_error.t) result
