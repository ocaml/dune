open Stdune
module Scrollbox = Dune_monitor.Scrollbox
module Help_box = Dune_monitor.Help_box
module Button = Dune_monitor.Button
module Renderer = Nottui.Renderer
module Ui = Nottui.Ui
module I = Notty.I
module A = Notty.A

let plain_image image =
  let buffer = Buffer.create 128 in
  Notty.Render.to_buffer
    buffer
    Notty.Cap.dumb
    (0, 0)
    (I.width image, I.height image)
    image;
  Buffer.contents buffer
;;

let print_image (width, height) image =
  let image = I.zcat [ image; I.char A.empty ' ' width height ] in
  for row = 0 to height - 1 do
    let buffer = Buffer.create 128 in
    Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
    printfn "|%s|" (Buffer.contents buffer)
  done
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
  let root = Lwd.observe (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.get body)) in
  let renderer = Renderer.make () in
  let rec draw size =
    let { Scrollbox.ui; _ } = Lwd.quick_sample root in
    Renderer.update renderer size ui;
    let image = Renderer.image renderer in
    if Lwd.is_damaged root then draw size else print_image size image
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
    |     |
    |klmn |
    |uvwx |
    |     |
    |qrst |
    |0123 |
    |     |
    |nopqrst |
    |xyz0123 |
    |789ABCD |
    |        |
    |abcdefg |
    |klmnopq |
    |uvwxyz0 |
    |        |
    |ok      |
    |        |
    |        |
    |        |
    |}]
;;

let%expect_test "scrollbar click, drag, and wheel move content" =
  let image =
    List.init 20 ~f:(fun row ->
      I.string A.empty (Printf.sprintf "%02d abcdefghijklmnop" row))
    |> I.vcat
  in
  let root =
    Lwd.observe
      (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom image)))
  in
  let renderer = Renderer.make () in
  let rec draw () =
    let { Scrollbox.ui; _ } = Lwd.quick_sample root in
    Renderer.update renderer (10, 6) ui;
    let image = Renderer.image renderer in
    if Lwd.is_damaged root
    then draw ()
    else (
      let buffer = Buffer.create 9 in
      Notty.Render.to_buffer buffer Notty.Cap.dumb (0, 0) (9, 1) image;
      printfn "top: |%s|" (Buffer.contents buffer))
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
  mouse (`Press `Left) (9, 0);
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
    top: |01 abcdef|
    handled: true
    top: |02 abcdef|
    handled: true
    handled: true
    top: |15 abcdef|
    handled: true
    top: |14 abcdef|
    handled: true
    top: |abcdefghi|
    handled: true
    top: |14 abcdef|
    handled: true
    handled: true
    top: |hijklmnop|
    handled: false
    |}]
;;

let exercise_scrollbar axis ~track ~padding ~grab =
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
      (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom body)))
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
  let cell cap image (x, y) =
    let image =
      I.crop ~l:x ~t:y image |> I.hsnap 1 ~align:`Left |> I.vsnap 1 ~align:`Top
    in
    let buffer = Buffer.create 32 in
    Notty.Render.to_buffer buffer cap (0, 0) (1, 1) image;
    Buffer.contents buffer
  in
  let print label =
    let image = draw () in
    let thumb = cell Notty.Cap.ansi (I.char A.(bg (gray 7)) ' ' 1 1) (0, 0) in
    let bar =
      String.init track ~f:(fun i ->
        if String.equal (cell Notty.Cap.ansi image (xy (padding + i) 1)) thumb
        then '#'
        else '.')
    in
    printfn "%s: %s |%s|" label (cell Notty.Cap.dumb image (xy padding 0)) bar
  in
  let mouse event i =
    let result = Renderer.dispatch_mouse renderer (event, xy (padding + i) 1, []) in
    assert (result = `Handled)
  in
  print "start";
  let sb = Lwd.quick_sample root in
  (match axis with
   | `Horizontal -> sb.hscroll ~dir:`Right
   | `Vertical -> sb.vscroll ~dir:`Down);
  print "step";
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
  Lwd.quick_release root
;;

let%expect_test "thumb geometry and anchored dragging in padded panes" =
  List.iter [ `Horizontal; `Vertical ] ~f:(fun axis ->
    exercise_scrollbar axis ~track:8 ~padding:3 ~grab:1);
  [%expect
    {|
    start: a |##......|
    step: b |###.....|
    same cell: n |...###..|
    middle: y |......##|
    end: y |......##|
    start again: j |..###...|
    past end: y |......##|
    start: a |##......|
    step: b |###.....|
    same cell: n |...###..|
    middle: y |......##|
    end: y |......##|
    start again: j |..###...|
    past end: y |......##|
    |}]
;;

let%expect_test "dragging on short tracks" =
  List.iter [ 2; 1 ] ~f:(fun track ->
    List.iter [ `Horizontal; `Vertical ] ~f:(fun axis ->
      exercise_scrollbar axis ~track ~padding:0 ~grab:0));
  [%expect
    {|
    start: a |#.|
    step: b |#.|
    same cell: b |#.|
    end: r |.#|
    start again: b |#.|
    past end: 4 |.#|
    start: a |#.|
    step: b |#.|
    same cell: b |#.|
    end: r |.#|
    start again: b |#.|
    past end: 4 |.#|
    start: a |#|
    step: b |#|
    same cell: b |#|
    end: b |#|
    start again: b |#|
    past end: 5 |#|
    start: a |#|
    step: b |#|
    same cell: b |#|
    end: b |#|
    start again: b |#|
    past end: 5 |#|
    |}]
;;

let%expect_test "help toggles and dismisses on keyboard and mouse input" =
  List.iter
    [ 40, 12; 8, 3 ]
    ~f:(fun (width, height) ->
      let term_size = Lwd.var (Dune_monitor.Drawing.Size.of_pair (width, height)) in
      let { Help_box.ui; toggle } =
        Help_box.make
          ~helper_attr:A.empty
          ~divider_attr:A.empty
          ~help_screen_lines:[ "Help goes here" ]
          ~term_size:(Lwd.get term_size)
      in
      let root = Lwd.observe ui in
      let renderer = Renderer.make () in
      let rec draw () =
        let ui = Lwd.quick_sample root in
        Renderer.update renderer (width, height) ui;
        let image = Renderer.image renderer in
        if Lwd.is_damaged root
        then draw ()
        else printfn "hidden: %b" (String.is_empty (String.trim (plain_image image)))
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
      Lwd.observe
        (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom image)))
    in
    let renderer = Renderer.make () in
    let rec draw () =
      let { Scrollbox.ui; _ } = Lwd.quick_sample root in
      Renderer.update renderer (6, 3) ui;
      let image = Renderer.image renderer in
      if Lwd.is_damaged root then draw () else print_image (6, 3) image
    in
    draw ();
    Lwd.quick_release root);
  [%expect
    {|
    |abc   |
    |def   |
    |ghi   |
    |abcdef|
    |      |
    |      |
    |abcde |
    |ghijk |
    |      |
    |abcde |
    |klmno |
    |      |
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
        Lwd.observe (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.return body))
      in
      let renderer = Renderer.make () in
      let rec stabilize () =
        let { Scrollbox.ui; _ } = Lwd.quick_sample root in
        Renderer.update renderer size ui;
        if Lwd.is_damaged root then stabilize () else Renderer.image renderer
      in
      let image = stabilize () in
      printfn "%dx%d" (I.width image) (I.height image);
      Lwd.quick_release root);
  [%expect
    {|
    0x0
    1x1
    0x0
    1x1 |}]
;;

let%expect_test "scrollbox page, top, and bottom navigation" =
  let image =
    List.init 25 ~f:(fun row -> I.string A.empty (Printf.sprintf "row %02d" row))
    |> I.vcat
  in
  let root =
    Lwd.observe
      (Scrollbox.make (Lwd.var Scrollbox.State.init) (Lwd.return (Ui.atom image)))
  in
  let renderer = Renderer.make () in
  let rec draw () =
    let sb = Lwd.quick_sample root in
    Renderer.update renderer (10, 6) sb.ui;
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
