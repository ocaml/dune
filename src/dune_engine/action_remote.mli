open Import

(** Whole-rule extraction and execution through a remote [Action_runner.t]. *)

type t

val sandbox_allowed : sandbox_config:Sandbox_config.t -> bool

val try_extract
  :  env:Env.t
  -> rule_digest:Digest.t
  -> run_id:Run_id.t
  -> always_rerun:bool
  -> targets:Targets.Validated.t
  -> skip_targets:Path.Build.Set.t
  -> stamp_file:[ `None | `Empty of Path.Build.t | `Capture_stdout of Path.Build.t ]
  -> job_slots:int
  -> inputs:Dep.Facts.For_sandboxing.t
  -> action:Action.t
  -> t option

val exec
  :  Action_runner.t
  -> t
  -> cancellation:Fiber.Cancel.t
  -> loc:Loc.t
  -> execution_parameters:Execution_parameters.t
  -> unit Fiber.t
