(** Bazel Remote Execution API (REAPI v2) client. *)

module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

type config =
  { endpoint : Grpc_client.endpoint
  ; instance_name : string
  ; headers : (string * string) list
  ; platform : (string * string) list
  ; ca_cert : string option
  ; skip_cache_lookup : bool
  ; do_not_cache : bool
  }

type t

val create : trace:Trace.t -> config -> t
val close : t -> unit Lwt.t
val clear_path_cache : t -> unit
val get_capabilities : t -> (Re.ServerCapabilities.t, string) result Lwt.t
val relative_path : from_dir:string -> target:string -> string

val execute_rule
  :  t
  -> Dune_rpc.Private.Remote_action.Request.Exec_rule.t
  -> Dune_rpc.Private.Remote_action.Request.Exec_rule.outcome Lwt.t
