open Import

module Effect : sig
  type t =
    | Quit
    | Open_loc of Lexbuf.Loc.t
    | Copy of string
end

val document
  :  state:Monitor_state.t
  -> term_size:Drawing.Size.t Lwd.t
  -> on_effect:(Effect.t -> unit)
  -> Ui.t Lwd.t
