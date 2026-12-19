open Import

val is_enabled : bool Lazy.t
val lock_dev_tool : Dune_pkg.Dev_tool.t -> unit Memo.t

(** Solve the tools of the group into its lock directory, replacing any
    previous solution. *)
val lock_tool_group : Workspace.Tool_group.t -> unit Memo.t

(** Lock the group when its lock directory is missing or out of sync. *)
val lock_tool_group_if_stale : Workspace.Tool_group.t -> unit Memo.t
