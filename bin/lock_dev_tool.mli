open Import

val is_enabled : bool Lazy.t
val lock_dev_tool : Dune_pkg.Dev_tool.t -> unit Memo.t

(** What the solver needs to lock a tool group that inherits [context]: the
    request for its lock directory, and the pins of the project. *)
val inherit_lock_request
  :  Workspace.Tool_group.t
  -> context:Context_name.t
  -> shared_packages:(Loc.t * Package_name.t) list option
  -> (Pkg.Lock.lock_dir_request * Dune_pkg.Pin.DB.t) Memo.t

(** Solve the tools of the group into its lock directory, replacing any
    previous solution. *)
val lock_tool_group : Workspace.Tool_group.t -> unit Memo.t
