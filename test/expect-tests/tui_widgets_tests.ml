open Stdune
module Scrollbox = Dune_tui__Scrollbox
module Help_box = Dune_tui__Help_box
module Button = Dune_tui__Button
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

let%expect_test "scroll offsets currently fail to move cached content" =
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
    |abcd |
    |klmn |
    |     |
    |abcd |
    |klmn |
    |     |
    |abcdefg |
    |klmnopq |
    |uvwxyz0 |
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

let%expect_test "scrollbar input currently fails to move cached content" =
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
      let buffer = Buffer.create 2 in
      Notty.Render.to_buffer buffer Notty.Cap.dumb (0, 0) (2, 1) image;
      printfn "top row: %s" (Buffer.contents buffer))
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
  mouse (`Press (`Scroll `Left)) (0, 0);
  draw ();
  mouse (`Press `Left) (0, 5);
  mouse `Drag (8, 5);
  mouse `Release (8, 5);
  draw ();
  mouse (`Press `Left) (0, 5);
  mouse `Release (0, 5);
  draw ();
  mouse (`Press `Middle) (9, 0);
  Lwd.quick_release root;
  [%expect
    {|
    top row: 00
    handled: true
    top row: 00
    handled: true
    top row: 00
    handled: true
    handled: true
    top row: 00
    handled: true
    top row: 00
    handled: true
    top row: 00
    handled: true
    top row: 00
    handled: true
    handled: true
    top row: 00
    handled: true
    top row: 00
    handled: false
    |}]
;;

let%expect_test "help toggles and dismisses on keyboard and mouse input" =
  List.iter
    [ 40, 12; 8, 3 ]
    ~f:(fun (width, height) ->
      let root =
        Lwd.observe
          (Help_box.make
             ~helper_attr:A.empty
             ~divider_attr:A.empty
             ~help_screen_lines:[ "Help goes here" ]
             ~width
             ~height)
      in
      let renderer = Renderer.make () in
      let draw () =
        let { Help_box.ui; toggle } = Lwd.quick_sample root in
        Renderer.update renderer (width, height) ui;
        printfn
          "hidden: %b"
          (String.is_empty (String.trim (plain_image (Renderer.image renderer))));
        toggle
      in
      let toggle = draw () in
      toggle ();
      let _toggle = draw () in
      printfn
        "key handled: %b"
        (Renderer.dispatch_key renderer (`ASCII 'x', []) = `Handled);
      let toggle = draw () in
      toggle ();
      let _toggle = draw () in
      printfn
        "click handled: %b"
        (Renderer.dispatch_mouse renderer (`Press `Left, (0, 0), []) = `Handled);
      let _toggle = draw () in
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

let%expect_test "scrollbox on degenerate viewports" =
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
      (match stabilize () with
       | image -> printfn "%dx%d" (I.width image) (I.height image)
       | exception exn -> printfn "raised: %s" (Printexc.to_string exn));
      Lwd.quick_release root);
  [%expect
    {|
    0x0
    1x1
    0x0
    1x1 |}]
;;

let%expect_test "help overlay intercepts keys over background pane (currently leaks)" =
  let bg_count = ref 0 in
  let background =
    Ui.atom (I.string A.empty "background")
    |> Ui.keyboard_area (function
      | `ASCII 'm', _ ->
        incr bg_count;
        `Handled
      | _ -> `Unhandled)
  in
  let help =
    Help_box.make
      ~helper_attr:A.empty
      ~divider_attr:A.empty
      ~help_screen_lines:[ "Help goes here" ]
      ~width:40
      ~height:12
  in
  let root =
    Lwd.observe
      (Lwd.map help ~f:(fun { Help_box.ui; toggle } -> Ui.zcat [ background; ui ], toggle))
  in
  let renderer = Renderer.make () in
  let draw () =
    let ui, toggle = Lwd.quick_sample root in
    Renderer.update renderer (40, 12) ui;
    toggle
  in
  let toggle = draw () in
  toggle ();
  let _toggle = draw () in
  ignore (Renderer.dispatch_key renderer (`ASCII 'm', []));
  let _toggle = draw () in
  let help_still_visible =
    not (String.equal (String.trim (plain_image (Renderer.image renderer))) "background")
  in
  printfn
    "background handled 'm': %d, help still visible: %b"
    !bg_count
    help_still_visible;
  (* Clean up global help_box state *)
  if help_still_visible then toggle ();
  Lwd.quick_release root;
  [%expect {| background handled 'm': 1, help still visible: true |}]
;;
