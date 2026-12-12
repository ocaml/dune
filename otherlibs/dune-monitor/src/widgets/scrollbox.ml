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

module Thumb_image = struct
  let track = A.gray 4
  let thumb = A.gray 7
  let thumb_ink = A.(fg thumb ++ bg track)
  let track_ink = A.(fg track ++ bg thumb)

  (* [start, stop) is measured in eighths of a cell. The minimum thumb
     length is one cell, so its two partial edges can never share a cell. *)
  let render ~ascii axis ~visible ~start ~stop =
    let solid n color =
      let w, h =
        match axis with
        | `Horizontal -> n, 1
        | `Vertical -> 1, n
      in
      I.char (A.bg color) ' ' w h
    in
    let edge pos ~leading =
      let split = pos mod 8 in
      if split = 0
      then I.empty
      else (
        (* U+258F..U+2589 fill from the left; U+2581..U+2587 fill from
           the bottom. Paint track ink on a thumb background for the
           complementary right/top blocks. *)
        let code, attr =
          match axis with
          | `Horizontal -> 0x2590 - split, if leading then track_ink else thumb_ink
          | `Vertical -> 0x2588 - split, if leading then thumb_ink else track_ink
        in
        I.uchar attr (Uchar.of_int code) 1 1)
    in
    let cat =
      match axis with
      | `Horizontal -> I.hcat
      | `Vertical -> I.vcat
    in
    cat
      (if ascii
       then
         List.init visible ~f:(fun i ->
           (* Paint every cell that participates in thumb hit-testing. *)
           if start < 8 * (i + 1) && 8 * i < stop
           then I.char thumb_ink '#' 1 1
           else I.char thumb_ink '.' 1 1)
       else
         [ solid (start / 8) track
         ; edge start ~leading:true
         ; solid ((stop / 8) - ((start + 7) / 8)) thumb
         ; edge stop ~leading:false
         ; solid (visible - ((stop + 7) / 8)) track
         ])
  ;;
end

let page_step visible = max 1 (visible - 1)
let scrollbar_wheel_step = 8

let scroll_delta visible dir =
  let dir =
    match dir with
    | `Down | `Right -> 1
    | `Up | `Left -> -1
  in
  dir * max 1 (visible / scrollbar_wheel_step)
;;

let scrollbar ~ascii axis visible total offset ~current_offset ~set ~mouse_position =
  if visible <= 0 || total <= visible
  then Ui.empty
  else (
    let scale value ~from ~into =
      int_of_float ((float_of_int value /. float_of_int from *. float_of_int into) +. 0.5)
    in
    let track = 8 * visible in
    let length = max 8 (scale visible ~from:total ~into:track) in
    let travel = track - length in
    let max_offset = total - visible in
    let thumb_start offset = scale offset ~from:max_offset ~into:travel in
    let origin = ref 0 in
    let mouse_handler ~x ~y = function
      | `Left ->
        let position = mouse_position ~x ~y in
        let cur = current_offset () in
        let start = thumb_start cur in
        let cell = 8 * position in
        let overlaps start = start < cell + 8 && cell < start + length in
        if not (overlaps start)
        then (
          let dir = if cell < start then -1 else 1 in
          let limit = min max_offset (max 0 (cur + (dir * page_step visible))) in
          (* Check at most one page, using the same rounded edges as the image. *)
          let rec page offset =
            if offset = limit || overlaps (thumb_start offset)
            then offset
            else page (offset + dir)
          in
          set (page cur);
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
                  then set cur
                  else (
                    let delta = 8 * (cursor - position) in
                    let target = min travel (max 0 (start + delta)) in
                    set (scale target ~from:travel ~into:max_offset))))
            , fun ~x:_ ~y:_ -> () ))
      | `Scroll dir ->
        set (current_offset () + scroll_delta visible dir);
        `Handled
      | _ -> `Unhandled
    in
    let start = thumb_start offset in
    let image = Thumb_image.render ~ascii axis ~visible ~start ~stop:(start + length) in
    Ui.mouse_area mouse_handler (Ui.atom image)
    |> Ui.permanent_sensor (fun ~x ~y ~w:_ ~h:_ () -> origin := mouse_position ~x ~y))
;;

let hscrollbar ~ascii visible total offset ~current_offset ~set =
  scrollbar
    ~ascii
    `Horizontal
    visible
    total
    offset
    ~current_offset
    ~set
    ~mouse_position:(fun ~x ~y:_ -> x)
;;

let vscrollbar ~ascii visible total offset ~current_offset ~set =
  scrollbar
    ~ascii
    `Vertical
    visible
    total
    offset
    ~current_offset
    ~set
    ~mouse_position:(fun ~x:_ ~y -> y)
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

let compute_layout ~bw ~bh ~width ~height =
  let hvisible = bw > 0 && width < bw in
  let vvisible = bh > 0 && height < bh in
  let hvisible = hvisible || (bw > 0 && vvisible && width = bw) in
  let vvisible = vvisible || (bh > 0 && hvisible && height = bh) in
  let state_w = decr_if width vvisible in
  let state_h = decr_if height hvisible in
  hvisible, vvisible, state_w, state_h
;;

let make ~ascii (state_var : State.t Lwd.var) t =
  let hscrollbar = hscrollbar ~ascii in
  let vscrollbar = vscrollbar ~ascii in
  let update_size ~bw ~bh ~w:width ~h:height =
    let state = Lwd.peek state_var in
    let _, _, state_w, state_h = compute_layout ~bw ~bh ~width ~height in
    let x = adjust_offset state_w bw state.x in
    let y = adjust_offset state_h bh state.y in
    if state.width <> width || state.height <> height || state.x <> x || state.y <> y
    then Lwd.set state_var { width; height; x; y }
  in
  let measure_size ~bw ~bh body =
    Ui.size_sensor (update_size ~bw ~bh) (Ui.resize ~w:0 ~h:0 ~sw:1 ~sh:1 body)
  in
  let compose_bars body (state : State.t) =
    let bw, bh = Ui.layout_width body, Ui.layout_height body in
    let hvisible, vvisible, state_w, state_h =
      compute_layout ~bw ~bh ~width:state.width ~height:state.height
    in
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
    let current_x () = adjust_offset state_w bw (Lwd.peek state_var).x in
    let current_y () = adjust_offset state_h bh (Lwd.peek state_var).y in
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
    let vscroll ~dir = set_vscroll (current_y () + scroll_delta state_h dir) in
    let hscroll ~dir = set_hscroll (current_x () + scroll_delta state_w dir) in
    let vscroll_page ~dir =
      let step = page_step state_h in
      match dir with
      | `Down -> set_vscroll (current_y () + step)
      | `Up -> set_vscroll (current_y () - step)
    in
    let scroll_top () = set_vscroll 0 in
    let scroll_bottom () = set_vscroll (max 0 (bh - state_h)) in
    let scroll_to ~y = set_vscroll y in
    let ( <-> ) = Ui.join_y
    and ( <|> ) = Ui.join_x in
    let box =
      match hvisible, vvisible with
      | false, false -> body
      | false, true ->
        crop body
        <|> vscrollbar state_h bh state_y ~current_offset:current_y ~set:set_vscroll
      | true, false ->
        crop body
        <-> hscrollbar state_w bw state_x ~current_offset:current_x ~set:set_hscroll
      | true, true ->
        crop body
        <|> vscrollbar state_h bh state_y ~current_offset:current_y ~set:set_vscroll
        <-> (hscrollbar state_w bw state_x ~current_offset:current_x ~set:set_hscroll
             <|> Ui.space 1 1)
    in
    bw, bh, box, vscroll, vscroll_page, scroll_top, scroll_bottom, scroll_to, hscroll
  in
  let open Lwd_syntax in
  let+ ui = t
  and+ size = Lwd.get state_var in
  let bw, bh, box, vscroll, vscroll_page, scroll_top, scroll_bottom, scroll_to, hscroll =
    compose_bars ui size
  in
  let mouse_handler ~x:_ ~y:_ = function
    | `Scroll ((`Up | `Down) as dir) ->
      vscroll ~dir;
      `Handled
    | _ -> `Unhandled
  in
  { ui = measure_size ~bw ~bh box |> Ui.mouse_area mouse_handler
  ; vscroll
  ; vscroll_page
  ; scroll_top
  ; scroll_bottom
  ; scroll_to
  ; hscroll
  }
;;
