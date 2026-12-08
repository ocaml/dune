open Import

val document
  :  state:Monitor_state.t
  -> term_size:(int * int) Lwd.t
  -> on_quit:(unit -> unit)
  -> Ui.t Lwd.t
