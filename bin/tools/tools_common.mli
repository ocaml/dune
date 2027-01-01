open Import

val which_command : unit Cmd.t
val install_command : unit Cmd.t
val exec_command : unit Cmd.t
val env_command : unit Cmd.t

(** [installed_exe_path group package exe] is where [package] of [group] installed
    [exe]. It is [None] if [exe] is not there, or if installing the group did not
    select [package] on this platform, in which case it can still be there as a
    dependency of a tool. *)
val installed_exe_path
  :  Workspace.Tool_group.t
  -> Package.Name.t
  -> string
  -> Path.t option
