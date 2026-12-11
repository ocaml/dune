module Style : sig
  type t =
    | Quiet
    | Short
    | Normal
    | Verbose
end

type t

val create : style:Style.t -> output:Format.formatter -> Monitor_state.t -> t
val print_status : t -> unit
val print_diagnostics : t -> Dune_rpc.Private.Diagnostic.t list -> unit
val refresh : t -> unit
val print_disconnected : t -> unit
val print_error : output:Format.formatter -> string -> unit
