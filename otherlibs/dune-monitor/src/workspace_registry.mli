open Import

module Instance : sig
  type t =
    { root : Path.External.t
    ; pid : Pid.t
    ; where : Dune_rpc.V1.Where.t
    }

  val format : t -> string
end

val discover : env:(string -> string option) -> Instance.t list
val format_list : Instance.t list -> string
