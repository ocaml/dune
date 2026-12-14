open Import

module Instance : sig
  type t =
    { root : Path.External.t
    ; pid : Pid.t
    ; where : Dune_rpc.V1.Where.t
    }
end

val discover : env:(string -> string option) -> Instance.t list
