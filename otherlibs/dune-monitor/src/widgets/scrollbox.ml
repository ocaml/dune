open Import

module State = struct
  type t =
    { width : int
    ; height : int
    ; x : int
    ; y : int
    }

  let init = { width = 0; height = 0; x = 0; y = 0 }
end

let adjust_offset visible total off =
  let off = if off + visible > total then total - visible else off in
  let off = if off < 0 then 0 else off in
  off
;;

let decr_if x cond = if cond then max 0 (x - 1) else x
let scrollbar_bg = Notty.A.gray 4
let scrollbar_fg = Notty.A.gray 7
let scrollbar_click_step = 3
let scrollbar_wheel_step = 8

let scroll visible offset ~set ~dir =
  let dir =
    match dir with
    | `Down | `Right -> 1
    | `Up | `Left -> -1
  in
  set (offset + (dir * max 1 (visible / scrollbar_wheel_step)))
;;

let scrollbar visible total offset ~set ~render ~mouse_position ~join =
  if visible <= 0 || total <= visible
  then Ui.empty
  else (
    let handle = max 1 (visible * visible / total) in
    let travel = visible - handle in
    let max_offset = total - visible in
    let prefix = offset * travel / max_offset in
    let suffix = travel - prefix in
    let origin = ref 0 in
    let mouse_handler ~x ~y = function
      | `Left ->
        let position = mouse_position ~x ~y in
        if position < prefix
        then (
          set (offset - max 1 (visible / scrollbar_click_step));
          `Handled)
        else if position >= prefix + handle
        then (
          set (offset + max 1 (visible / scrollbar_click_step));
          `Handled)
        else (
          (* Presses are local to the bar; Nottui reports drags in screen cells. *)
          let origin = !origin in
          let previous = ref position in
          `Grab
            ( (fun ~x ~y ->
                let cursor = mouse_position ~x ~y - origin in
                if travel > 0 && cursor <> !previous
                then (
                  previous := cursor;
                  if cursor <= 0
                  then set 0
                  else if cursor >= visible - 1
                  then set max_offset
                  else if cursor = position
                  then set offset
                  else (
                    let target = min travel (max 0 (prefix + (cursor - position))) in
                    (* Round up to the first offset that draws at [target]. *)
                    set (((target * max_offset) + travel - 1) / travel))))
            , fun ~x:_ ~y:_ -> () ))
      | `Scroll dir ->
        scroll visible offset ~set ~dir;
        `Handled
      | _ -> `Unhandled
    in
    Ui.mouse_area
      mouse_handler
      (join
         (render prefix scrollbar_bg)
         (join (render handle scrollbar_fg) (render suffix scrollbar_bg)))
    |> Ui.permanent_sensor (fun ~x ~y ~w:_ ~h:_ () -> origin := mouse_position ~x ~y))
;;

let hscrollbar visible total offset ~set =
  scrollbar
    visible
    total
    offset
    ~set
    ~render:(fun size color -> Ui.atom Notty.(I.char (A.bg color) ' ' size 1))
    ~mouse_position:(fun ~x ~y:_ -> x)
    ~join:Ui.join_x
;;

let vscrollbar visible total offset ~set =
  scrollbar
    visible
    total
    offset
    ~set
    ~render:(fun size color -> Ui.atom Notty.(I.char (A.bg color) ' ' 1 size))
    ~mouse_position:(fun ~x:_ ~y -> y)
    ~join:Ui.join_y
;;

type t =
  { ui : Ui.t
  ; vscroll : dir:[ `Down | `Up ] -> unit
  ; vscroll_page : dir:[ `Down | `Up ] -> unit
  ; scroll_top : unit -> unit
  ; scroll_bottom : unit -> unit
  ; scroll_to : y:int -> unit
  ; hscroll : dir:[ `Right | `Left ] -> unit
  }

let make (state_var : State.t Lwd.var) t =
  let update_size ~w:width ~h:height =
    let state = Lwd.peek state_var in
    if state.width <> width || state.height <> height
    then Lwd.set state_var { state with width; height }
  in
  let measure_size body =
    Ui.size_sensor update_size (Ui.resize ~w:0 ~h:0 ~sw:1 ~sh:1 body)
  in
  let compose_bars body (state : State.t) =
    let bw, bh = Ui.layout_width body, Ui.layout_height body in
    let hvisible = bw > 0 && state.width < bw in
    let vvisible = bh > 0 && state.height < bh in
    let hvisible = hvisible || (bw > 0 && vvisible && state.width = bw) in
    let vvisible = vvisible || (bh > 0 && hvisible && state.height = bh) in
    let state_w = decr_if state.width vvisible in
    let state_h = decr_if state.height hvisible in
    let state_x = adjust_offset state_w bw state.x in
    let state_y = adjust_offset state_h bh state.y in
    (* Wrapping [body] with [Ui.join_z Ui.empty] allocates a fresh UI node with
       an empty render cache so [Ui.shift_area] does not inherit a stale cached
       unshifted image from [body]. *)
    let crop b =
      Ui.resize
        ~sw:1
        ~sh:1
        ~w:0
        ~h:0
        (Ui.shift_area state_x state_y (Ui.join_z Ui.empty b))
    in
    let set_vscroll y =
      let y = adjust_offset state_h bh y in
      let state = Lwd.peek state_var in
      if state.y <> y then Lwd.set state_var { state with y }
    in
    let set_hscroll x =
      let x = adjust_offset state_w bw x in
      let state = Lwd.peek state_var in
      if state.x <> x then Lwd.set state_var { state with x }
    in
    let vscroll_page ~dir =
      let step = max 1 (state_h - 1) in
      match dir with
      | `Down -> set_vscroll (state_y + step)
      | `Up -> set_vscroll (state_y - step)
    in
    let scroll_top () = set_vscroll 0 in
    let scroll_bottom () = set_vscroll (max 0 (bh - state_h)) in
    let scroll_to ~y = set_vscroll y in
    let ( <-> ) = Ui.join_y
    and ( <|> ) = Ui.join_x in
    let box =
      match hvisible, vvisible with
      | false, false -> body
      | false, true -> crop body <|> vscrollbar state_h bh state_y ~set:set_vscroll
      | true, false -> crop body <-> hscrollbar state_w bw state_x ~set:set_hscroll
      | true, true ->
        crop body
        <|> vscrollbar state_h bh state_y ~set:set_vscroll
        <-> (hscrollbar state_w bw state_x ~set:set_hscroll <|> Ui.space 1 1)
    in
    ( box
    , scroll state_h state_y ~set:set_vscroll
    , vscroll_page
    , scroll_top
    , scroll_bottom
    , scroll_to
    , scroll state_w state_x ~set:set_hscroll )
  in
  let open Lwd_syntax in
  let+ ui = t
  and+ size = Lwd.get state_var in
  let box, vscroll, vscroll_page, scroll_top, scroll_bottom, scroll_to, hscroll =
    compose_bars ui size
  in
  let mouse_handler ~x:_ ~y:_ = function
    | `Scroll ((`Up | `Down) as dir) ->
      vscroll ~dir;
      `Handled
    | _ -> `Unhandled
  in
  { ui = measure_size box |> Ui.mouse_area mouse_handler
  ; vscroll
  ; vscroll_page
  ; scroll_top
  ; scroll_bottom
  ; scroll_to
  ; hscroll
  }
;;
