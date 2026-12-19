open Import

(** Action runners are instances capable of executing build actions outside of
    the main dune process.

    Local action runners execute individual processes inside an external worker
    (for isolating unsafe actions). Remote action runners execute whole rules
    using the Csexp-encoded [Dune_rpc.Remote_action] protocol (for backends such
    as Bazel's Remote Execution API). *)

type kind =
  | Local
  | Remote

type rule_outcome =
  | Completed of Dune_rpc.Remote_action.Request.Exec_rule.Completed.t
  | Timed_out of Dune_rpc.Remote_action.Request.Exec_rule.Timed_out.t
  | Failed of string

type t

(** [run t] is to be run by the RPC server. *)
val run : t -> unit Fiber.t

(** [stop t] is to be run by the RPC server. *)
val stop : t -> unit Fiber.t

val create : kind:kind -> Action_runner_name.t -> Pid.t -> connection_fd:Fd.t -> t
val name : t -> Action_runner_name.t
val pid : t -> Pid.t
val is_remote : t -> bool
val ensure_ready : t -> unit Fiber.t

(** [exec_process t ~run_id ~cancellation process] dispatches [process] to a
    [Local] action runner as part of [run_id]. If [cancellation] fires, the
    corresponding build is cancelled in the worker. *)
val exec_process
  :  t
  -> run_id:Run_id.t
  -> cancellation:Fiber.Cancel.t
  -> Process_runner.request
  -> Process_runner.response Fiber.t

(** [exec_rule t ~run_id ~cancellation request] dispatches a whole rule to a
    [Remote] action runner as part of [run_id]. *)
val exec_rule
  :  t
  -> run_id:Run_id.t
  -> cancellation:Fiber.Cancel.t
  -> Dune_rpc.Remote_action.Request.Exec_rule.t
  -> rule_outcome Fiber.t

val complete_build : t -> run_id:Run_id.t -> cancellation:Fiber.Cancel.t -> unit Fiber.t
