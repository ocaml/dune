open Import

module Instance : sig
  module Mode : sig
    type t =
      | Watch
      | Batch

    val compare : t -> t -> Ordering.t
    val to_string : t -> string
  end

  type t =
    { root : Path.External.t
    ; pid : Pid.t
    ; where : Dune_rpc.V1.Where.t
    ; mode : Mode.t
    }
end

val discover : env:(string -> string option) -> Instance.t list
