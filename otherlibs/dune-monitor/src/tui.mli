val run : state:Monitor_state.t -> quit:unit Lwt.t -> on_quit:(unit -> unit) -> unit Lwt.t
