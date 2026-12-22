[@@@alert unstable "The API of this library is not stable and may change without notice."]
[@@@alert "-unstable"]

module Loc = Dune_rpc.Private.Rule_plugin.Loc

module Sexp : sig
  include module type of Dune_rpc.Private.Rule_plugin.Sexp

  val list : t list -> t
  val quoted : string -> t

  (** [var name] constructs the variable percent form [%{name}]. *)
  val var : string -> t

  (** [macro name payload] constructs the macro percent form
      [%{name:payload}]. *)
  val macro : string -> string -> t

  (** [parse_single s] parses a single s-expression in Dune syntax. Raises
      [Invalid_argument] if [s] is not a valid single s-expression. *)
  val parse_single : string -> t

  (** [parse_many s] parses zero or more s-expressions in Dune syntax. Raises
      [Invalid_argument] if [s] contains a syntax error. *)
  val parse_many : string -> t list
end

(** Raise a located user error that Dune renders directly at [loc] without
    wrapping it as an unexpected plugin failure. *)
val error : loc:Loc.t -> string -> _

module Make
    (Fiber : Dune_rpc.Private.Fiber)
    (Chan : sig
       type t
     end)
    (_ :
       Dune_rpc.Private.Client.S with type 'a fiber := 'a Fiber.t and type chan := Chan.t) : sig
  module Request : sig
    type t

    val loc : t -> Loc.t
    val arguments : t -> Sexp.Ast.t list

    (** [decode decoder request] decodes [arguments request] as a sequence of
        s-expressions using [decoder], preserving source locations for error
        reporting. *)
    val decode : 'a Sexp.Decoder.t -> t -> 'a
  end

  (** Serve rule-generation requests on an established RPC channel until Dune
      disconnects. The caller supplies the fiber implementation and drives its
      event loop. Dune provides the client identity in the plugin process's
      environment.

      The callback receives a {!Request.t} for each [(plugin.NAME ...)]
      invocation and returns the stanzas that should replace it. Invocations in
      the same [dune] file are processed in source order; requests from
      different directories may arrive concurrently.

      Errors raised with {!error}, {!Sexp.Decoder}, or [Stdune.User_error.raise]
      are reported directly as user errors at their source location. Other
      uncaught exceptions are reported as plugin failures at the invocation. *)
  val run : Chan.t -> f:(Request.t -> Sexp.t list Fiber.t) -> unit Fiber.t
end
