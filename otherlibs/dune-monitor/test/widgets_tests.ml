open Stdune
open Test_helpers
module Scrollbox = Dune_monitor.Scrollbox
module Help_box = Dune_monitor.Help_box
module Button = Dune_monitor.Button
module Renderer = Nottui.Renderer
module Ui = Nottui.Ui
module I = Notty.I
module A = Notty.A

let plain_image image =
  render_plain_rows ~size:(I.width image, I.height image) image |> String.concat ~sep:""
;;

let print_image ((width, height) as size) image =
  Test_helpers.print_image ~size (I.zcat [ image; I.char A.empty ' ' width height ])
;;

let stabilize_scrollbox renderer size root =
  let rec loop () =
    let sb = Lwd.quick_sample root in
    Renderer.update renderer size sb.Scrollbox.ui;
    let image = Renderer.image renderer in
    if Lwd.is_damaged root then loop () else sb, image
  in
  loop ()
;;

let%expect_test "scroll offsets move content, resize, and shrink cleanly" =
  let body =
    Lwd.var
      (Ui.atom
         (I.vcat
            (List.map
               [ "abcdefghij"
               ; "klmnopqrst"
               ; "uvwxyz0123"
               ; "456789ABCD"
               ; "EFGHIJKLMN"
               ; "OPQRSTUVWX"
               ]
               ~f:(I.string A.empty))))
  in
  let root =
    Lwd.observe
      (Scrollbox.make ~ascii:false (Lwd.var Scrollbox.State.init) (Lwd.get body))
  in
  let renderer = Renderer.make () in
  let draw size =
    let _, image = stabilize_scrollbox renderer size root in
    print_image size image
  in
  draw (5, 3);
  let { Scrollbox.vscroll; _ } = Lwd.quick_sample root in
  vscroll ~dir:`Down;
  draw (5, 3);
  for _ = 1 to 20 do
    let { Scrollbox.hscroll; _ } = Lwd.quick_sample root in
    hscroll ~dir:`Right
  done;
  draw (5, 3);
  draw (8, 4);
  for _ = 1 to 20 do
    let { Scrollbox.hscroll; vscroll; _ } = Lwd.quick_sample root in
    hscroll ~dir:`Left;
    vscroll ~dir:`Up
  done;
  draw (8, 4);
  Lwd.set body (Ui.atom (I.string A.empty "ok"));
  draw (8, 4);
  Lwd.quick_release root;
  [%expect
    {|
    |abcd |
    |klmn |
    | ▋   |
    |klmn▆|
    |uvwx▆|
    | ▋   |
    |qrst▆|
    |0123▆|
    |  ▍  |
    |nopqrst▄|
    |xyz0123 |
    |789ABCD |
    |  ▏     |
    |abcdefg |
    |klmnopq▄|
    |uvwxyz0 |
    |    ▉   |
    |ok      |
    |        |
    |        |
    |        |
    |}]
;;

let render_cell cap image =
  let buf = Buffer.create 32 in
  Notty.Render.to_buffer buf cap (0, 0) (1, 1) image;
  Buffer.contents buf
;;

let cell_at (x, y) image = I.crop ~l:x ~t:y image

(* The same partial block can represent opposite ends of the thumb depending
   on which color is ink. *)
let describe_thumb_cell pos image =
  let image = cell_at pos image in
  let glyph = render_cell Notty.Cap.dumb image in
  let colored = render_cell Notty.Cap.ansi image in
  let matches attr =
    String.equal colored (render_cell Notty.Cap.ansi (I.string attr glyph))
  in
  let thumb = A.gray 7 in
  let track = A.gray 4 in
  if String.equal glyph " " && matches (A.bg thumb)
  then "#"
  else if String.equal glyph " " && matches (A.bg track)
  then "."
  else if matches A.(fg thumb ++ bg track)
  then "+" ^ glyph
  else if matches A.(fg track ++ bg thumb)
  then "-" ^ glyph
  else Printf.sprintf "unexpected %S" colored
;;

let%expect_test "scrollbar coverage on both axes" =
  let show ~visible ~total offsets =
    let root =
      Lwd.observe
        (Scrollbox.make
           ~ascii:false
           (Lwd.var Scrollbox.State.init)
           (Lwd.return (Ui.atom (I.char A.empty 'x' total total))))
    in
    let renderer = Renderer.make () in
    let rec draw () =
      let sb = Lwd.quick_sample root in
      Renderer.update renderer (visible + 1, visible + 1) sb.ui;
      let image = Renderer.image renderer in
      if Lwd.is_damaged root then draw () else image
    in
    ignore (draw ());
    ignore
      (List.fold_left offsets ~init:0 ~f:(fun prev offset ->
         for _ = prev + 1 to offset do
           (Lwd.quick_sample root).hscroll ~dir:`Right
         done;
         (Lwd.quick_sample root).scroll_to ~y:offset;
         let image = draw () in
         let bar pos =
           List.init visible ~f:(fun i -> describe_thumb_cell (pos i) image)
           |> String.concat ~sep:""
         in
         printfn
           "%2d: %s | %s"
           offset
           (bar (fun i -> i, visible))
           (bar (fun i -> visible, i));
         offset));
    Lwd.quick_release root
  in
  show ~visible:8 ~total:64 [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 55; 56 ];
  show ~visible:4 ~total:10 [ 0; 1; 2; 3; 6 ];
  show ~visible:2 ~total:64 [ 0; 31; 62 ];
  show ~visible:1 ~total:64 [ 0; 63 ];
  [%expect
    {|
     0: #....... | #.......
     1: -▏+▏...... | +▇-▇......
     2: -▎+▎...... | +▆-▆......
     3: -▍+▍...... | +▅-▅......
     4: -▌+▌...... | +▄-▄......
     5: -▋+▋...... | +▃-▃......
     6: -▊+▊...... | +▂-▂......
     7: -▉+▉...... | +▁-▁......
     8: .#...... | .#......
    55: ......-▉+▉ | ......+▁-▁
    56: .......# | .......#
     0: #+▋.. | #-▃..
     1: -▍#.. | +▅#..
     2: -▊#+▍. | +▂#-▅.
     3: .-▎+▉. | .+▆-▁.
     6: ..-▍# | ..+▅#
     0: #. | #.
    31: -▌+▌ | +▄-▄
    62: .# | .#
     0: # | #
    63: # | # |}]
;;

let%expect_test "scrollbar click, drag, and wheel move content" =
  let image =
    List.init 20 ~f:(fun row ->
      I.string A.empty (Printf.sprintf "%02d abcdefghijklmnop" row))
    |> I.vcat
  in
  let root =
    Scrollbox.make
      ~ascii:false
      (Lwd.var Scrollbox.State.init)
      (Lwd.return (Ui.atom image))
    |> Lwd.map ~f:(fun (sb : Scrollbox.t) -> sb.ui)
    |> Lwd.observe
  in
  let renderer = Renderer.make () in
  let draw () =
    let image = stabilize_ui renderer (10, 6) root in
    let top = List.hd (render_plain_rows ~size:(9, 1) image) in
    printfn "top: |%s|" top
  in
  let mouse event position =
    let result = Renderer.dispatch_mouse renderer (event, position, []) in
    match event with
    | `Release -> ()
    | `Press _ | `Drag -> printfn "handled: %b" (result = `Handled)
  in
  draw ();
  mouse (`Press `Left) (9, 4);
  mouse `Release (9, 4);
  draw ();
  mouse (`Press (`Scroll `Down)) (0, 0);
  draw ();
  mouse (`Press `Left) (9, 1);
  mouse `Drag (9, 4);
  mouse `Release (9, 4);
  draw ();
  mouse (`Press `Left) (9, 0);
  mouse `Release (9, 0);
  draw ();
  mouse (`Press `Left) (8, 5);
  mouse `Release (8, 5);
  draw ();
  mouse (`Press `Left) (0, 5);
  mouse `Release (0, 5);
  draw ();
  mouse (`Press `Left) (0, 5);
  mouse `Drag (8, 5);
  mouse `Release (8, 5);
  draw ();
  mouse (`Press `Middle) (9, 0);
  Lwd.quick_release root;
  [%expect
    {|
    top: |00 abcdef|
    handled: true
    top: |04 abcdef|
    handled: true
    top: |05 abcdef|
    handled: true
    handled: true
    top: |15 abcdef|
    handled: true
    top: |11 abcdef|
    handled: true
    top: |fghijklmn|
    handled: true
    top: |1 abcdefg|
    handled: true
    handled: true
    top: |hijklmnop|
    handled: false
    |}]
;;

let%expect_test "track presses relative to the painted thumb" =
  let run axis ~track ~initial clicks =
    let body, xy, across =
      match axis with
      | `Horizontal ->
        I.string A.empty "abcdefghijklmnopqrstuvwxyz012345", (fun i j -> i, j), 1
      | `Vertical total ->
        ( List.init total ~f:(fun row -> I.string A.empty (Printf.sprintf "%04d" row))
          |> I.vcat
        , (fun i j -> j, i)
        , 4 )
    in
    let root =
      Lwd.observe
        (Scrollbox.make
           ~ascii:false
           (Lwd.var Scrollbox.State.init)
           (Lwd.return (Ui.atom body)))
    in
    let renderer = Renderer.make () in
    let draw () = stabilize_scrollbox renderer (xy track (across + 1)) root in
    let sb, _ = draw () in
    for _ = 1 to initial do
      sb.hscroll ~dir:`Right
    done;
    ignore (draw ());
    List.iter clicks ~f:(fun (cell, count) ->
      let pos = xy cell across in
      for _ = 1 to count do
        assert (Renderer.dispatch_mouse renderer (`Press `Left, pos, []) = `Handled);
        ignore (Renderer.dispatch_mouse renderer (`Release, pos, []));
        ignore (draw ())
      done;
      let image = Renderer.image renderer in
      printfn
        "cell %d x%d: %s |%s|"
        cell
        count
        (List.hd (render_plain_rows ~size:(across, 1) image))
        (describe_thumb_cell pos image));
    Lwd.quick_release root
  in
  run (`Vertical 2000) ~track:20 ~initial:0 [ 15, 1; 15, 76; 15, 1; 15, 2 ];
  run `Horizontal ~track:8 ~initial:1 [ 2, 1; 3, 1; 3, 1 ];
  run `Horizontal ~track:8 ~initial:1 [ 4, 1 ];
  run `Horizontal ~track:8 ~initial:23 [ 4, 1; 4, 1 ];
  run (`Vertical 32) ~track:2 ~initial:0 [ 1, 1; 1, 2 ];
  run (`Vertical 32) ~track:1 ~initial:0 [ 0, 1 ];
  [%expect
    {|
    cell 15 x1: 0019 |.|
    cell 15 x76: 1463 |.|
    cell 15 x1: 1466 |-▇|
    cell 15 x2: 1466 |-▇|
    cell 2 x1: b |+▎|
    cell 3 x1: f |+▎|
    cell 3 x1: f |+▎|
    cell 4 x1: i |.|
    cell 4 x1: t |-▊|
    cell 4 x1: t |-▊|
    cell 1 x1: 0001 |.|
    cell 1 x2: 0002 |-▇|
    cell 0 x1: 0000 |#|
    |}]
;;

let%expect_test "track presses before redraw in a padded pane" =
  let body =
    List.init 32 ~f:(fun y ->
      List.init 11 ~f:(fun i -> Printf.sprintf "%02d:%02d" (5 * i) y)
      |> String.concat ~sep:""
      |> I.string A.empty)
    |> I.vcat
  in
  let sb =
    Scrollbox.make ~ascii:false (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom body))
  in
  let renderer = Renderer.make () in
  let left, top = 3, 2 in
  let width, height = 11, 8 in
  let screen x y = left + x, top + y in
  let vertical = screen width 5 in
  let horizontal = screen 6 height in
  let root =
    Lwd.observe
      (Lwd.map sb ~f:(fun { Scrollbox.ui; _ } ->
         Ui.join_y (Ui.space 0 top) (Ui.join_x (Ui.space left 0) ui)))
  in
  let draw () = stabilize_ui renderer (screen (width + 1) (height + 1)) root in
  let record () =
    let image = draw () in
    let corner = List.hd (render_plain_rows ~size:(5, 1) (cell_at (left, top) image)) in
    printfn
      "x:y=%s vertical=%s horizontal=%s"
      corner
      (describe_thumb_cell vertical image)
      (describe_thumb_cell horizontal image)
  in
  let mouse event pos = Renderer.dispatch_mouse renderer (event, pos, []) in
  ignore (draw ());
  (* Start away from both origins so a reset on either axis is visible. *)
  for _ = 1 to 5 do
    ignore (mouse (`Press (`Scroll `Down)) horizontal)
  done;
  for _ = 1 to 2 do
    ignore (mouse (`Press (`Scroll `Down)) vertical)
  done;
  record ();
  let click pos =
    assert (mouse (`Press `Left) pos = `Handled);
    ignore (mouse `Release pos)
  in
  for _ = 1 to 3 do
    click vertical
  done;
  record ();
  click horizontal;
  click horizontal;
  (* The third press grabs the fractional edge reached before a redraw. *)
  assert (mouse (`Press `Left) horizontal = `Handled);
  assert (mouse `Drag (screen (width - 1) height) = `Handled);
  assert (mouse `Drag horizontal = `Handled);
  ignore (mouse `Release horizontal);
  record ();
  Lwd.quick_release root;
  [%expect
    {|
    x:y=05:02 vertical=. horizontal=.
    x:y=05:13 vertical=-▆ horizontal=.
    x:y=20:13 vertical=-▆ horizontal=+▎
    |}]
;;

let exercise_scrollbar ~ascii axis ~track ~padding ~grab =
  let xy along across =
    match axis with
    | `Horizontal -> along, across
    | `Vertical -> across, along
  in
  let body =
    let letters = "abcdefghijklmnopqrstuvwxyz012345" in
    match axis with
    | `Horizontal -> I.string A.empty letters
    | `Vertical ->
      List.init (String.length letters) ~f:(fun i -> I.char A.empty letters.[i] 1 1)
      |> I.vcat
  in
  let root =
    Lwd.observe
      (Scrollbox.make ~ascii (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom body)))
  in
  let renderer = Renderer.make () in
  let rec draw () =
    let { Scrollbox.ui; _ } = Lwd.quick_sample root in
    let ui =
      match axis with
      | `Horizontal -> Ui.join_x (Ui.space padding 0) ui
      | `Vertical -> Ui.join_y (Ui.space 0 padding) ui
    in
    Renderer.update renderer (xy (padding + track) 2) ui;
    let image = Renderer.image renderer in
    if Lwd.is_damaged root then draw () else image
  in
  let content image = render_cell Notty.Cap.dumb (cell_at (xy padding 0) image) in
  let print label =
    let image = draw () in
    let bar =
      List.init track ~f:(fun i ->
        let pos = xy (padding + i) 1 in
        if ascii
        then render_cell Notty.Cap.dumb (cell_at pos image)
        else describe_thumb_cell pos image)
      |> String.concat ~sep:""
    in
    printfn "%s: %s |%s|" label (content image) bar
  in
  let mouse event i =
    let result = Renderer.dispatch_mouse renderer (event, xy (padding + i) 1, []) in
    assert (result = `Handled)
  in
  let drag_edge edge endpoint =
    mouse (`Press `Left) edge;
    mouse `Drag edge;
    print "same edge";
    mouse `Drag endpoint;
    print "edge to endpoint";
    mouse `Drag edge;
    mouse `Release edge;
    print "back at edge"
  in
  print "start";
  let sb = Lwd.quick_sample root in
  (match axis with
   | `Horizontal -> sb.hscroll ~dir:`Right
   | `Vertical -> sb.vscroll ~dir:`Down);
  print "step";
  if track = 8 then drag_edge 2 7;
  mouse (`Press `Left) grab;
  mouse `Drag grab;
  print "same cell";
  if track > 2
  then (
    mouse `Drag (track / 2);
    print "middle");
  mouse `Drag (track - 1);
  print "end";
  mouse `Drag 0;
  print "start again";
  mouse `Drag track;
  print "past end";
  mouse `Release track;
  if track = 8
  then (
    let sb = Lwd.quick_sample root in
    (match axis with
     | `Horizontal -> sb.hscroll ~dir:`Left
     | `Vertical -> sb.vscroll ~dir:`Up);
    print "step back";
    drag_edge 5 0);
  Lwd.quick_release root
;;

let%expect_test "thumb geometry and anchored dragging in padded panes" =
  List.iter [ `Horizontal; `Vertical ] ~f:(fun axis ->
    exercise_scrollbar ~ascii:false axis ~track:8 ~padding:3 ~grab:1);
  [%expect
    {|
    start: a |##......|
    step: b |-▎#+▎.....|
    same edge: b |-▎#+▎.....|
    edge to endpoint: y |......##|
    back at edge: b |-▎#+▎.....|
    same cell: b |-▎#+▎.....|
    middle: n |...-▎#+▎..|
    end: y |......##|
    start again: a |##......|
    past end: y |......##|
    step back: x |.....-▊#+▊|
    same edge: x |.....-▊#+▊|
    edge to endpoint: a |##......|
    back at edge: x |.....-▊#+▊|
    start: a |##......|
    step: b |+▆#-▆.....|
    same edge: b |+▆#-▆.....|
    edge to endpoint: y |......##|
    back at edge: b |+▆#-▆.....|
    same cell: b |+▆#-▆.....|
    middle: n |...+▆#-▆..|
    end: y |......##|
    start again: a |##......|
    past end: y |......##|
    step back: x |.....+▂#-▂|
    same edge: x |.....+▂#-▂|
    edge to endpoint: a |##......|
    back at edge: x |.....+▂#-▂|
    |}]
;;

let%expect_test "dragging on short tracks" =
  List.iter [ 2; 1 ] ~f:(fun track ->
    List.iter [ `Horizontal; `Vertical ] ~f:(fun axis ->
      exercise_scrollbar ~ascii:false axis ~track ~padding:0 ~grab:0));
  [%expect
    {|
    start: a |#.|
    step: b |#.|
    same cell: b |#.|
    end: 4 |.#|
    start again: a |#.|
    past end: 4 |.#|
    start: a |#.|
    step: b |#.|
    same cell: b |#.|
    end: 4 |.#|
    start again: a |#.|
    past end: 4 |.#|
    start: a |#|
    step: b |#|
    same cell: b |#|
    end: b |#|
    start again: b |#|
    past end: b |#|
    start: a |#|
    step: b |#|
    same cell: b |#|
    end: b |#|
    start again: b |#|
    past end: b |#|
    |}]
;;

let%expect_test "ASCII thumb cells match hit-testing, dragging and short tracks" =
  let transcript axis =
    exercise_scrollbar ~ascii:true axis ~track:8 ~padding:3 ~grab:1;
    List.iter [ 2; 1 ] ~f:(fun track ->
      exercise_scrollbar ~ascii:true axis ~track ~padding:0 ~grab:0);
    [%expect.output]
  in
  let horizontal = transcript `Horizontal in
  let vertical = transcript `Vertical in
  if String.equal horizontal vertical
  then print_string horizontal
  else Printf.printf "Horizontal:\n%sVertical:\n%s" horizontal vertical;
  [%expect
    {|
    start: a |##......|
    step: b |###.....|
    same edge: b |###.....|
    edge to endpoint: y |......##|
    back at edge: b |###.....|
    same cell: b |###.....|
    middle: n |...###..|
    end: y |......##|
    start again: a |##......|
    past end: y |......##|
    step back: x |.....###|
    same edge: x |.....###|
    edge to endpoint: a |##......|
    back at edge: x |.....###|
    start: a |#.|
    step: b |#.|
    same cell: b |#.|
    end: 4 |.#|
    start again: a |#.|
    past end: 4 |.#|
    start: a |#|
    step: b |#|
    same cell: b |#|
    end: b |#|
    start again: b |#|
    past end: b |#| |}]
;;

let%expect_test "help toggles and dismisses on keyboard and mouse input" =
  List.iter
    [ 40, 12; 8, 3 ]
    ~f:(fun (width, height) ->
      let term_size = Lwd.var (Dune_monitor.Drawing.Size.of_pair (width, height)) in
      let { Help_box.ui; toggle; close = _ } =
        Help_box.make
          ~ascii:false
          ~helper_attr:A.empty
          ~divider_attr:A.empty
          ~help_screen_lines:[ "Help goes here" ]
          ~term_size:(Lwd.get term_size)
      in
      let root = Lwd.observe ui in
      let renderer = Renderer.make () in
      let draw () =
        let image = stabilize_ui renderer (width, height) root in
        printfn "hidden: %b" (String.is_empty (String.trim (plain_image image)))
      in
      draw ();
      toggle ();
      draw ();
      printfn
        "key handled: %b"
        (Renderer.dispatch_key renderer (`ASCII 'x', []) = `Handled);
      draw ();
      toggle ();
      draw ();
      printfn
        "click handled: %b"
        (Renderer.dispatch_mouse renderer (`Press `Left, (0, 0), []) = `Handled);
      draw ();
      Lwd.quick_release root);
  [%expect
    {|
    hidden: true
    hidden: false
    key handled: true
    hidden: true
    hidden: false
    click handled: true
    hidden: true
    hidden: true
    hidden: false
    key handled: true
    hidden: true
    hidden: false
    click handled: true
    hidden: true |}]
;;

let%expect_test "buttons invoke their action and leave unrelated keys unhandled" =
  let count = ref 0 in
  let ui = Button.of_ (Ui.atom (I.string A.empty "?")) (fun () -> incr count) in
  let renderer = Renderer.make () in
  Renderer.update renderer (1, 1) ui;
  printfn
    "click handled: %b"
    (Renderer.dispatch_mouse renderer (`Press `Left, (0, 0), []) = `Handled);
  printfn "count: %d" !count;
  printfn "key handled: %b" (Renderer.dispatch_key renderer (`ASCII 'x', []) = `Handled);
  [%expect
    {|
    click handled: true
    count: 1
    key handled: false |}]
;;

let%expect_test "single scrollbars and cross-axis scrollbar visibility" =
  let images =
    [ I.vcat (List.map [ "abc"; "def"; "ghi"; "jkl"; "mno" ] ~f:(I.string A.empty))
    ; I.string A.empty "abcdefghij"
    ; I.vcat
        (List.map
           [ "abcdef"; "ghijkl"; "mnopqr"; "stuvwx"; "yz0123" ]
           ~f:(I.string A.empty))
    ; I.vcat (List.map [ "abcdefghij"; "klmnopqrst"; "uvwxyz0123" ] ~f:(I.string A.empty))
    ]
  in
  List.iter images ~f:(fun image ->
    let root =
      Scrollbox.make
        ~ascii:false
        (Lwd.var Scrollbox.State.init)
        (Lwd.return (Ui.atom image))
      |> Lwd.map ~f:(fun (sb : Scrollbox.t) -> sb.ui)
      |> Lwd.observe
    in
    let renderer = Renderer.make () in
    print_image (6, 3) (stabilize_ui renderer (6, 3) root);
    Lwd.quick_release root);
  [%expect
    {|
    |abc   |
    |def  ▂|
    |ghi   |
    |abcdef|
    |      |
    |   ▋  |
    |abcde |
    |ghijk |
    |    ▏ |
    |abcde |
    |klmno▅|
    |  ▌   |
    |}]
;;

let%expect_test "scrollbox handles empty content and degenerate viewports safely" =
  List.iter
    [ Ui.empty, (0, 0)
    ; Ui.empty, (1, 1)
    ; Ui.atom (I.string A.empty "abcdef"), (0, 0)
    ; Ui.atom (I.vcat [ I.string A.empty "abcdef"; I.string A.empty "ghijkl" ]), (1, 1)
    ]
    ~f:(fun (body, size) ->
      let root =
        Scrollbox.make ~ascii:false (Lwd.var Scrollbox.State.init) (Lwd.return body)
        |> Lwd.map ~f:(fun (sb : Scrollbox.t) -> sb.ui)
        |> Lwd.observe
      in
      let renderer = Renderer.make () in
      let image = stabilize_ui renderer size root in
      printfn "%dx%d" (I.width image) (I.height image);
      Lwd.quick_release root);
  [%expect
    {|
    0x0
    1x1
    0x0
    1x1 |}]
;;

let%expect_test "ASCII scrollbox keeps wheel, paging, resize and shrink behavior" =
  let exercise ascii =
    let full =
      Ui.atom
        (List.init 20 ~f:(fun row ->
           I.string A.empty (Printf.sprintf "%02d abcdefghijklmnop" row))
         |> I.vcat)
    in
    let body = Lwd.var full in
    let root =
      Lwd.observe (Scrollbox.make ~ascii (Lwd.var Scrollbox.State.init) (Lwd.get body))
    in
    let renderer = Renderer.make () in
    let snapshots = ref [] in
    let draw ((w, h) as size) =
      let sb, image = stabilize_scrollbox renderer size root in
      let content = render_plain_rows ~size:(max 0 (w - 1), max 0 (h - 1)) image in
      snapshots := (I.width image, I.height image, content) :: !snapshots;
      sb
    in
    ignore (draw (6, 4));
    assert (
      Renderer.dispatch_mouse renderer (`Press (`Scroll `Down), (5, 1), []) = `Handled);
    let sb = draw (6, 4) in
    sb.vscroll_page ~dir:`Down;
    sb.hscroll ~dir:`Right;
    let sb = draw (6, 4) in
    sb.scroll_bottom ();
    ignore (draw (8, 6));
    Lwd.set body (Ui.atom (I.string A.empty "λ"));
    ignore (draw (8, 6));
    Lwd.set body full;
    List.iter [ 0, 0; 1, 1; 6, 4 ] ~f:(fun size -> ignore (draw size));
    Lwd.quick_release root;
    !snapshots
  in
  printfn "same content and dimensions: %b" (Poly.equal (exercise true) (exercise false));
  [%expect {| same content and dimensions: true |}]
;;

let%expect_test "scrollbox page, top, and bottom navigation" =
  let image =
    List.init 25 ~f:(fun row -> I.string A.empty (Printf.sprintf "row %02d" row))
    |> I.vcat
  in
  let root =
    Lwd.observe
      (Scrollbox.make
         ~ascii:false
         (Lwd.var Scrollbox.State.init)
         (Lwd.return (Ui.atom image)))
  in
  let renderer = Renderer.make () in
  let draw () =
    let sb, img = stabilize_scrollbox renderer (10, 6) root in
    let top = List.hd (render_plain_rows ~size:(9, 1) img) in
    printfn "top: |%s|" (String.trim top);
    sb
  in
  let sb = draw () in
  sb.vscroll_page ~dir:`Down;
  let sb = draw () in
  sb.scroll_bottom ();
  let sb = draw () in
  sb.vscroll_page ~dir:`Up;
  let sb = draw () in
  sb.scroll_top ();
  ignore (draw ());
  Lwd.quick_release root;
  [%expect
    {|
    top: |row 00|
    top: |row 05|
    top: |row 19|
    top: |row 14|
    top: |row 00| |}]
;;

let%expect_test "scrollbox burst scrolling and offset clamping across shrink/grow" =
  let full_body =
    Ui.atom
      (List.init 20 ~f:(fun row -> I.string A.empty (Printf.sprintf "row %02d" row))
       |> I.vcat)
  in
  let body = Lwd.var full_body in
  let root =
    Lwd.observe
      (Scrollbox.make ~ascii:false (Lwd.var Scrollbox.State.init) (Lwd.get body))
  in
  let renderer = Renderer.make () in
  let rec draw () =
    let sb = Lwd.quick_sample root in
    Renderer.update renderer (10, 5) sb.ui;
    let img = Renderer.image renderer in
    if Lwd.is_damaged root
    then draw ()
    else (
      let buf = Buffer.create 9 in
      Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0) (9, 1) img;
      printfn "top: |%s|" (String.trim (Buffer.contents buf));
      sb)
  in
  let sb = draw () in
  sb.vscroll ~dir:`Down;
  sb.vscroll ~dir:`Down;
  sb.vscroll ~dir:`Down;
  let sb = draw () in
  sb.scroll_bottom ();
  ignore (draw ());
  Lwd.set body (Ui.atom (I.string A.empty "short"));
  ignore (draw ());
  Lwd.set body full_body;
  ignore (draw ());
  Lwd.quick_release root;
  [%expect
    {|
    top: |row 00|
    top: |row 03|
    top: |row 15|
    top: |short|
    top: |row 00| |}]
;;
