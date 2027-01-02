(** Dune RPC action-runner worker serving [Dune_rpc.Private.Remote_action]. *)

val run : name:string -> rpc_fd:int -> client:Reapi_client.t -> unit Lwt.t
