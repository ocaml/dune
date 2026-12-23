open Import

val lock_dev_tool : Dune_pkg.Dev_tool.t -> unit Memo.t

(** Lock the dev tool when package management or dev tool locking is enabled. *)
val lock_dev_tool_if_enabled : Dune_pkg.Dev_tool.t -> unit Memo.t

(** Solve the tools of the group into its lock directory, replacing any
    previous solution. *)
val lock_tool_group : Workspace.Tool_group.t -> unit Memo.t

(** Lock the group when its lock directory is missing or out of sync. *)
val lock_tool_group_if_stale : Workspace.Tool_group.t -> unit Memo.t
