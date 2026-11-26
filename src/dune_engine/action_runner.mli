open Import

(** Action runners are instances capable of executing build processes outside
    of the main dune process.

    They are intended for isolating unsafe actions. For now, eligible actions
    are user-defined actions and preprocessor invocations. They are not meant
    to run performance-sensitive or explicitly whitelisted toolchain commands,
    such as compiler invocations or ocamldep. *)

type t

(** [run t] is to be run by the RPC server. *)
val run : t -> unit Fiber.t

(** [stop t] is to be run by the RPC server. *)
val stop : t -> unit Fiber.t

val create : Action_runner_name.t -> Pid.t -> connection_fd:Fd.t -> t
val ensure_ready : t -> unit Fiber.t

(** [exec_process t ~run_id ~cancellation ~fds process] dispatches [process]
    and transfers [fds] to [t] as part of [run_id]. The caller retains
    ownership of [fds] and must keep them open until the call finishes. If
    [cancellation] fires, the corresponding build is cancelled in the worker. *)
val exec_process
  :  t
  -> run_id:Run_id.t
  -> cancellation:Fiber.Cancel.t
  -> fds:Fd.t list
  -> Process_runner.request
  -> Process_runner.response Fiber.t

val complete_build : t -> run_id:Run_id.t -> cancellation:Fiber.Cancel.t -> unit Fiber.t
