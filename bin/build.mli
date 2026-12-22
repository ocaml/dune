open Import

val run_build_system
  :  action_runner:Dune_engine.Action_runner.t option
  -> run_id:Dune_engine.Run_id.t
  -> request:(Dune_rules.Main.build_system -> unit Action_builder.t)
  -> (unit, [ `Already_reported ]) result Fiber.t

val build : unit Cmd.t

val run_build_command_poll
  :  common:Common.t
  -> config:Dune_config.t
  -> sticky_goal:unit Action_builder.t option
  -> unit

val run_build_command
  :  common:Common.t
  -> config:Dune_config.t
  -> request:(Dune_rules.Main.build_system -> unit Action_builder.t)
  -> unit

val describe
  :  Common.Builder.t
  -> context_name:Dune_engine.Context_name.t
  -> (Workspace_root.t -> Dune_rules.Main.build_system -> Super_context.t -> 'a Memo.t)
  -> 'a
