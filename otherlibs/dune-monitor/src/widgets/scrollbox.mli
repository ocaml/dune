open Import

module State : sig
  type t

  val init : t
end

type t =
  { ui : Ui.t
  ; vscroll : dir:[ `Up | `Down ] -> unit
  ; vscroll_page : dir:[ `Up | `Down ] -> unit
  ; scroll_top : unit -> unit
  ; scroll_bottom : unit -> unit
  ; scroll_to : y:int -> unit
  ; hscroll : dir:[ `Left | `Right ] -> unit
  }

val make : ascii:bool -> State.t Lwd.var -> Ui.t Lwd.t -> t Lwd.t
