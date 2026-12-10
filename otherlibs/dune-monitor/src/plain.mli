type t

val create : quiet:bool -> Monitor_state.t -> t
val print_status : t -> unit
val print_diagnostics : t -> Dune_rpc.Private.Diagnostic.t list -> unit
val refresh : t -> unit
val print_disconnected : t -> unit
val print_error : string -> unit
