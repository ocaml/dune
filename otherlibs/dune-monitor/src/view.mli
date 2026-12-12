open Import

val document
  :  ascii:bool
  -> state:Monitor_state.t
  -> term_size:Drawing.Size.t Lwd.t
  -> on_quit:(unit -> unit)
  -> Ui.t Lwd.t
