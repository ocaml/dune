open Import

type t =
  { ui : Ui.t Lwd.t
  ; toggle : unit -> unit
  ; close : unit -> unit
  }

val make
  :  ascii:bool
  -> helper_attr:A.t
  -> divider_attr:A.t
  -> help_screen_lines:string list
  -> term_size:Drawing.Size.t Lwd.t
  -> t
