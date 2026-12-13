(** [dune rpc list] lists all RPC requests and notifications supported by the
    running server along with their supported versions. *)
val cmd : unit Cmdliner.Cmd.t
