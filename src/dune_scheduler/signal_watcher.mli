(** Make sure that the pipe used to wait for Ctrl-C on Windows exists. It is
    shared by all the watchers of the process. Does nothing on Unix. *)
val ensure_windows_pipe : unit -> unit

val init : print_ctrl_c_warning:bool -> Event.Queue.t -> Thread.t
