(** conversion functions for build system -> rpc diagnostics *)

open Import

val diagnostic_of_error : Build_system_error.t -> Dune_rpc.Diagnostic.t
