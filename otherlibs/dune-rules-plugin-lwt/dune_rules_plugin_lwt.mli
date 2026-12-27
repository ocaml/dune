[@@@alert unstable "The API of this library is not stable and may change without notice."]
[@@@alert "-unstable"]

module Loc = Dune_rules_plugin.Loc
module Path = Dune_rules_plugin.Path
module Sexp = Dune_rules_plugin.Sexp
module Query = Dune_rules_plugin.Query

module Request : sig
  type t

  val loc : t -> Loc.t
  val dir : t -> Path.t
  val project_root : t -> Path.t
  val arguments : t -> Sexp.Ast.t list
  val decode : 'a Sexp.Decoder.t -> t -> 'a
  val error : t -> string -> _
  val errorf : t -> ('a, unit, string, _) format4 -> 'a

  (** [query request q] evaluates [q] in Dune in the context of [request].
      Combined queries are batched into a single RPC request; pure queries
      perform no RPC round-trip.

      It is not safe to store or cache queried values across requests. Any
      queried value used to produce stanzas must be re-fetched with [query] on
      every request so Dune tracks its dependencies. *)
  val query : t -> 'a Query.t -> 'a Lwt.t
end

val error : loc:Loc.t -> string -> _
val errorf : loc:Loc.t -> ('a, unit, string, _) format4 -> 'a

(** Connect to Dune's main RPC server using standard discovery and serve
    rule-generation requests until Dune disconnects. The caller drives the
    Lwt event loop.

    The callback receives a {!Request.t} for each [(plugin.NAME ...)]
    invocation and returns the stanzas that should replace it. Invocations in
    the same [dune] file are processed in source order; requests from different
    directories may arrive concurrently.

    Errors raised with {!error}, {!Sexp.Decoder}, or [Stdune.User_error.raise]
    are reported directly as user errors at their source location. Other
    uncaught exceptions are reported as plugin failures at the invocation. *)
val run : (Request.t -> Sexp.t list Lwt.t) -> unit Lwt.t
