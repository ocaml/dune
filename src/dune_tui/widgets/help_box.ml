open Import
open Lwd.O

let vsnap_or_leave ~height img =
  if I.height img < height then I.vsnap ~align:`Middle height img else img
;;

let dialogue_box ~attr ~title ~title_attr ~width ~height image =
  Drawing.box_with_title ~attr ~title ~title_attr image
  |> vsnap_or_leave ~height
  |> Drawing.hsnap_or_leave ~width
;;

type t =
  { ui : Ui.t Lwd.t
  ; toggle : unit -> unit
  }

let make ~helper_attr ~divider_attr ~help_screen_lines ~term_size =
  let enabled = Lwd.var false in
  let focus_handle = Nottui.Focus.make () in
  let set_enabled value =
    if value then Nottui.Focus.request focus_handle else Nottui.Focus.release focus_handle;
    Lwd.set enabled value
  in
  let toggle () = set_enabled (not (Lwd.peek enabled)) in
  let ui =
    let+ is_enabled = Lwd.get enabled
    and+ focus = Nottui.Focus.status focus_handle
    and+ width, height = term_size in
    if not is_enabled
    then Ui.empty
    else (
      let image =
        let img = List.map help_screen_lines ~f:(I.string helper_attr) |> I.vcat in
        [ img
        ; I.string A.empty ""
        ; I.string helper_attr "🐪 Developed by the Dune team 🐪"
          |> I.hsnap ~align:`Middle (I.width img)
        ]
        |> I.vcat
        |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
        |> dialogue_box
             ~attr:divider_attr
             ~title:"Help"
             ~title_attr:helper_attr
             ~width
             ~height
      in
      (* Any mouse actions should close the help screen. *)
      let mouse_handler ~x:_ ~y:_ = function
        | `Left | `Middle | `Right | `Scroll _ ->
          set_enabled false;
          `Handled
      in
      (* Any keyboard actions should close the help screen. *)
      let keyboard_handler : Ui.key -> Ui.may_handle = function
        | _ ->
          set_enabled false;
          `Handled
      in
      Ui.atom image
      |> Ui.mouse_area mouse_handler
      |> Ui.keyboard_area ~focus keyboard_handler)
  in
  { ui; toggle }
;;
