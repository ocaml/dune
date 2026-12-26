(** Command-line interface for [dune-reapi]. *)

type options =
  { endpoint : string
  ; instance_name : string
  ; headers : (string * string) list
  ; platform : (string * string) list
  ; ca_cert : string option
  ; skip_cache_lookup : bool
  ; do_not_cache : bool
  ; check_capabilities : bool
  ; rpc_fd : int option
  ; trace_fd : int option
  ; name : string
  }

val parse_argv : string array -> ([ `Help | `Run of options ], string) result
val main : unit -> unit
