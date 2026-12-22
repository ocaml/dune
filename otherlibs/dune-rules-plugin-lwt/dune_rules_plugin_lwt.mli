[@@@alert unstable "The API of this library is not stable and may change without notice."]
[@@@alert "-unstable"]

module Loc = Dune_rules_plugin.Loc
module Sexp = Dune_rules_plugin.Sexp

(** Connect to Dune's main RPC server using standard discovery and serve
    rule-generation requests until Dune disconnects. The caller drives the
    Lwt event loop.

    The callback receives the located arguments of a [(plugin.NAME ...)]
    invocation and returns the stanzas that should replace it. Invocations in
    the same [dune] file are processed in source order; requests from different
    directories may arrive concurrently. *)
val run : (Sexp.Ast.t list -> Sexp.t list Lwt.t) -> unit Lwt.t
