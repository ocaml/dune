open Stdune

val with_dune_watch
  :  ?watch_mode_args:string list
  -> ?env:string list
  -> (Pid.t -> 'a Fiber.t)
  -> 'a Fiber.t

val dune_build : Rpc.Client.t -> string -> unit Fiber.t

(** Close only this connection when the callback returns. *)
val with_client
  :  ?handler:Rpc.Client.Handler.t
  -> (Rpc.Client.t -> 'a Fiber.t)
  -> 'a Fiber.t

(** Like [with_client], but shut down the server on exit. *)
val run_client
  :  ?handler:Rpc.Client.Handler.t
  -> (Rpc.Client.t -> 'a Fiber.t)
  -> 'a Fiber.t

val run : (unit -> 'a Fiber.t) -> 'a
val wait_for_file : string -> unit Fiber.t
val sleep : float -> unit Fiber.t

val run_rpc_build_and_disconnect
  :  target:string
  -> ready_file:string
  -> cancelled_file:string
  -> unit Fiber.t
