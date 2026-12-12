open Import

val run
  :  ascii:bool
  -> state:Monitor_state.t
  -> workspace_root:Path.External.t
  -> quit:unit Lwt.t
  -> on_quit:(unit -> unit)
  -> unit Lwt.t
