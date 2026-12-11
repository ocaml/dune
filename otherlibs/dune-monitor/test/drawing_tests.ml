open Stdune
module Drawing = Dune_monitor.Drawing
module A = Notty.A
module I = Notty.I

let render image =
  let buffer = Buffer.create 128 in
  Notty.Render.to_buffer
    buffer
    Notty.Cap.ansi
    (0, 0)
    (I.width image, I.height image)
    image;
  Buffer.contents buffer
;;

let print_image image =
  let width, height = I.width image, I.height image in
  printfn "%dx%d" width height;
  Test_helpers.print_image ~size:(width, height) image
;;

let%expect_test "8-bit drawing colors: palette, cube, and grayscale boundaries" =
  let colors =
    A.
      [ 0, black
      ; 1, red
      ; 2, green
      ; 3, yellow
      ; 4, blue
      ; 5, magenta
      ; 6, cyan
      ; 7, white
      ; 8, lightblack
      ; 9, lightred
      ; 10, lightgreen
      ; 11, lightyellow
      ; 12, lightblue
      ; 13, lightmagenta
      ; 14, lightcyan
      ; 15, lightwhite
      ; 16, rgb ~r:0 ~g:0 ~b:0
      ; 67, rgb ~r:1 ~g:2 ~b:3
      ; 231, rgb ~r:5 ~g:5 ~b:5
      ; 232, gray 0
      ; 255, gray 23
      ]
  in
  let matches =
    List.for_all colors ~f:(fun (index, color) ->
      let color8 = Ansi_color.RGB8.of_int index in
      let actual =
        Drawing.pp_to_image
          ~w:80
          (Pp.tag
             (User_message.Style.Ansi_styles
                [ `Fg_8_bit_color color8; `Bg_8_bit_color color8 ])
             (Pp.verbatim "color"))
      in
      let expected = I.string A.(fg color ++ bg color) "color" in
      String.equal (render actual) (render expected))
  in
  printfn "%b" matches;
  [%expect {| true |}]
;;

let%expect_test "24-bit drawing colors preserve each channel" =
  let actual =
    Drawing.pp_to_image
      ~w:80
      (Pp.tag
         (User_message.Style.Ansi_styles
            [ `Fg_24_bit_color (Ansi_color.RGB24.make ~red:17 ~green:83 ~blue:249)
            ; `Bg_24_bit_color (Ansi_color.RGB24.make ~red:240 ~green:51 ~blue:7)
            ])
         (Pp.verbatim "color"))
  in
  let expected =
    I.string A.(fg (rgb_888 ~r:17 ~g:83 ~b:249) ++ bg (rgb_888 ~r:240 ~g:51 ~b:7)) "color"
  in
  printfn "%b" (String.equal (render actual) (render expected));
  [%expect {| true |}]
;;

let%expect_test "drawing preserves user-message styles" =
  let styles =
    let open User_message.Style in
    A.
      [ Loc, st bold
      ; Error, st bold ++ fg red
      ; Warning, st bold ++ fg magenta
      ; Kwd, st bold ++ fg blue
      ; Id, st bold ++ fg yellow
      ; Prompt, st bold ++ fg green
      ; Hint, st italic ++ fg white
      ; Details, fg lightblack
      ; Ok, st italic ++ fg green
      ; Debug, st underline ++ fg lightcyan
      ; Success, st bold ++ fg green
      ]
  in
  let matches =
    List.for_all styles ~f:(fun (style, attr) ->
      let actual = Drawing.pp_to_image ~w:80 (Pp.tag style (Pp.verbatim "message")) in
      String.equal (render actual) (render (I.string attr "message")))
  in
  printfn "%b" matches;
  [%expect {| true |}]
;;

let%expect_test "drawing preserves named ANSI colors and text attributes" =
  let colors =
    A.
      [ `Fg_black, `Bg_black, black
      ; `Fg_red, `Bg_red, red
      ; `Fg_green, `Bg_green, green
      ; `Fg_yellow, `Bg_yellow, yellow
      ; `Fg_blue, `Bg_blue, blue
      ; `Fg_magenta, `Bg_magenta, magenta
      ; `Fg_cyan, `Bg_cyan, cyan
      ; `Fg_white, `Bg_white, white
      ; `Fg_bright_black, `Bg_bright_black, lightblack
      ; `Fg_bright_red, `Bg_bright_red, lightred
      ; `Fg_bright_green, `Bg_bright_green, lightgreen
      ; `Fg_bright_yellow, `Bg_bright_yellow, lightyellow
      ; `Fg_bright_blue, `Bg_bright_blue, lightblue
      ; `Fg_bright_magenta, `Bg_bright_magenta, lightmagenta
      ; `Fg_bright_cyan, `Bg_bright_cyan, lightcyan
      ; `Fg_bright_white, `Bg_bright_white, lightwhite
      ]
  in
  let styles =
    List.map colors ~f:(fun (foreground, background, color) ->
      [ foreground; background ], A.(fg color ++ bg color))
    @ A.
        [ [ `Fg_default; `Bg_default ], empty
        ; [ `Bold; `Dim; `Italic; `Underline ], st bold ++ st italic ++ st underline
        ]
  in
  let matches =
    List.for_all styles ~f:(fun (styles, attr) ->
      let actual =
        Drawing.pp_to_image
          ~w:80
          (Pp.tag (User_message.Style.Ansi_styles styles) (Pp.verbatim "styled"))
      in
      String.equal (render actual) (render (I.string attr "styled")))
  in
  printfn "%b" matches;
  [%expect {| true |}]
;;

let%expect_test "drawing preserves nested message styles" =
  let actual =
    Drawing.pp_to_image
      ~w:80
      (Pp.tag
         User_message.Style.Error
         (Pp.concat
            [ Pp.verbatim "before"
            ; Pp.tag User_message.Style.Warning (Pp.verbatim "inside")
            ; Pp.verbatim "after"
            ]))
  in
  let expected =
    I.hcat
      [ I.string A.(st bold ++ fg red) "before"
      ; I.string A.(st bold ++ fg magenta) "inside"
      ; I.string A.(st bold ++ fg red) "after"
      ]
  in
  printfn "nested style preserved: %b" (String.equal (render actual) (render expected));
  [%expect {| nested style preserved: true |}]
;;

let%expect_test "drawing expands tabs in every formatting box" =
  let pp =
    Pp.concat
      ~sep:(Pp.char '|')
      [ Pp.seq (Pp.char '!') (Pp.char '?')
      ; Pp.char '\t'
      ; Pp.verbatim "a\t界"
      ; Pp.char '.'
      ]
  in
  List.iter
    [ Pp.box pp; Pp.vbox pp; Pp.hbox pp; Pp.hvbox pp; Pp.hovbox pp ]
    ~f:(fun pp -> print_image (Drawing.pp_to_image ~w:80 pp));
  print_image (Drawing.pp_to_image ~w:80 (Pp.hbox (Pp.text "x\ty")));
  print_image (Drawing.pp_to_image ~w:80 Pp.nop);
  [%expect
    {|
    13x1
    |!?|  |a  界|.|
    13x1
    |!?|  |a  界|.|
    13x1
    |!?|  |a  界|.|
    13x1
    |!?|  |a  界|.|
    13x1
    |!?|  |a  界|.|
    4x1
    |x  y|
    0x1
    ||
    |}]
;;

let%expect_test "drawing wraps break hints at narrow widths" =
  let pp = Pp.concat ~sep:Pp.space [ Pp.verbatim "one"; Pp.verbatim "two" ] in
  print_image (Drawing.pp_to_image ~w:4 (Pp.hvbox pp));
  print_image (Drawing.pp_to_image ~w:80 (Pp.vbox pp));
  print_image (Drawing.pp_to_image ~w:4 (Pp.hbox pp));
  print_image
    (Drawing.pp_to_image
       ~w:80
       (Pp.seq (Pp.verbatim "one") (Pp.seq Pp.newline (Pp.verbatim "two"))));
  [%expect
    {|
    3x2
    |one|
    |two|
    3x2
    |one|
    |two|
    7x1
    |one two|
    3x2
    |one|
    |two| |}]
;;

let%expect_test "drawing horizontal rules at zero, one, and several cells" =
  List.iter [ 0; 1; 3 ] ~f:(fun w ->
    print_image (Drawing.horizontal_rule ~ascii:false ~attr:A.empty ~w));
  [%expect
    {|
    0x1
    ||
    1x1
    |―|
    3x1
    |―――| |}]
;;

let%expect_test "drawing titled borders clips titles and preserves multiline content" =
  List.iter
    [ I.empty; I.string A.empty "x" ]
    ~f:(fun image ->
      print_image
        (Drawing.box_with_title
           ~ascii:false
           ~attr:A.empty
           ~title:"wide"
           ~title_attr:A.empty
           image));
  let image = I.vcat [ I.string A.empty "abcdefgh"; I.string A.empty "second" ] in
  print_image
    (Drawing.box_with_title
       ~ascii:false
       ~attr:A.empty
       ~title:"Hi"
       ~title_attr:A.empty
       image);
  [%expect
    {|
    2x2
    |id|
    |╚╝|
    3x3
    |wid|
    |║x║|
    |╚═╝|
    10x4
    |╔═╡ Hi ╞═╗|
    |║abcdefgh║|
    |║second  ║|
    |╚════════╝| |}]
;;

let%expect_test "ASCII frames preserve dimensions, clipping and Unicode content" =
  let images =
    [ I.empty
    ; I.string A.empty "λ"
    ; I.vcat [ I.string A.empty "λbcdefgh"; I.string A.empty "second" ]
    ]
  in
  List.iter images ~f:(fun image ->
    let box ascii =
      Drawing.box_with_title ~ascii ~attr:A.empty ~title:"Hi" ~title_attr:A.empty image
    in
    let ascii = box true in
    let unicode = box false in
    assert (I.width ascii = I.width unicode && I.height ascii = I.height unicode);
    print_image ascii);
  List.iter [ 0; 1; 3 ] ~f:(fun w ->
    print_image (Drawing.horizontal_rule ~ascii:true ~attr:A.empty ~w));
  [%expect
    {|
    2x2
    |Hi|
    |++|
    3x3
    | Hi|
    ||λ||
    |+-+|
    10x4
    |+-+ Hi +-+|
    ||λbcdefgh||
    ||second  ||
    |+--------+|
    0x1
    ||
    1x1
    |-|
    3x1
    |---| |}]
;;

let%expect_test "drawing sanitizes control characters and invalid UTF-8" =
  let raw = "a\x1bb\x00c\x7fd\xc2\x85e\xfff\ng" in
  let sanitized = Drawing.sanitize_string raw in
  printfn "%S" sanitized;
  ignore (I.string A.empty sanitized);
  print_image (Drawing.pp_to_image ~w:80 (Pp.verbatim "ok\x1b[31mred\x00end"));
  [%expect
    {|
    "a b c d e\239\191\189f g"
    14x1
    |ok [31mred end| |}]
;;

let%expect_test "drawing hsnap_or_leave, title sanitization, and zero-width pp" =
  let img = I.string A.empty "abcd" in
  List.iter [ 2; 4; 8 ] ~f:(fun width -> print_image (Drawing.hsnap_or_leave ~width img));
  print_image
    (Drawing.box_with_title
       ~ascii:false
       ~attr:A.empty
       ~title:"a\nb\x1bc"
       ~title_attr:A.empty
       (I.string A.empty "abcdefghij"));
  ignore (Drawing.pp_to_image ~w:0 (Pp.text "zero width"));
  printfn "zero-width pp ok: true";
  [%expect
    {|
    4x1
    |abcd|
    4x1
    |abcd|
    8x1
    |  abcd|
    12x3
    |╔╡ a b c ╞═╗|
    |║abcdefghij║|
    |╚══════════╝|
    zero-width pp ok: true |}]
;;

let%expect_test "drawing handles embedded newlines in Pp.verbatim and Pp.char" =
  let check label pp =
    match Drawing.pp_to_image ~w:80 pp with
    | img ->
      printfn "%s: ok" label;
      print_image img
    | exception Invalid_argument _ -> printfn "%s: raised Invalid_argument" label
  in
  check "verbatim" (Pp.verbatim "line1\nline2");
  check "char" (Pp.seq (Pp.verbatim "a") (Pp.seq (Pp.char '\n') (Pp.verbatim "b")));
  [%expect
    {|
    verbatim: ok
    5x2
    |line1|
    |line2|
    char: ok
    1x2
    |a|
    |b| |}]
;;

let%expect_test "clipboard base64, OSC 52, truncation, format_loc, and write_osc52" =
  let module Clipboard = Dune_monitor.Clipboard in
  List.iter
    [ "", ""
    ; "f", "Zg=="
    ; "fo", "Zm8="
    ; "foo", "Zm9v"
    ; "foob", "Zm9vYg=="
    ; "fooba", "Zm9vYmE="
    ; "foobar", "Zm9vYmFy"
    ; "\x00\xff\x80", "AP+A"
    ; "café", "Y2Fmw6k="
    ]
    ~f:(fun (input, expected) ->
      let actual = Clipboard.base64_encode input in
      assert (String.equal actual expected));
  printfn "base64 vectors ok: true";
  let std_seq = Clipboard.osc52_sequence ~tmux:false "hello" in
  let tmux_seq = Clipboard.osc52_sequence ~tmux:true "hello" in
  printfn "standard: %S" std_seq;
  printfn "tmux: %S" tmux_seq;
  let huge_ascii = String.make (Clipboard.max_bytes + 128) 'a' in
  let expected_ascii =
    Clipboard.osc52_sequence ~tmux:false (String.make Clipboard.max_bytes 'a')
  in
  printfn
    "ascii >64KiB truncated: %b"
    (String.equal (Clipboard.osc52_sequence ~tmux:false huge_ascii) expected_ascii);
  let utf8_boundary = String.make (Clipboard.max_bytes - 1) 'a' ^ "é" in
  let expected_utf8 =
    Clipboard.osc52_sequence ~tmux:false (String.make (Clipboard.max_bytes - 1) 'a')
  in
  printfn
    "utf8 boundary truncated cleanly: %b"
    (String.equal (Clipboard.osc52_sequence ~tmux:false utf8_boundary) expected_utf8);
  let mk_loc ~fname ~lnum ~bol ~cnum : Lexbuf.Loc.t =
    let pos =
      { Lexing.pos_fname = fname; pos_lnum = lnum; pos_bol = bol; pos_cnum = cnum }
    in
    { Lexbuf.Loc.start = pos; stop = pos }
  in
  let show_loc label loc =
    let res = Option.value (Clipboard.format_loc loc) ~default:"none" in
    printfn "%s: %s" label res
  in
  show_loc "file:line:col" (mk_loc ~fname:"src/foo.ml" ~lnum:12 ~bol:10 ~cnum:13);
  show_loc "col 1" (mk_loc ~fname:"src/foo.ml" ~lnum:12 ~bol:0 ~cnum:0);
  show_loc "col <= 0" (mk_loc ~fname:"src/foo.ml" ~lnum:12 ~bol:5 ~cnum:0);
  show_loc "line <= 0" (mk_loc ~fname:"src/foo.ml" ~lnum:0 ~bol:0 ~cnum:0);
  show_loc "empty fname" (mk_loc ~fname:"" ~lnum:12 ~bol:0 ~cnum:0);
  show_loc "blank fname" (mk_loc ~fname:"   " ~lnum:12 ~bol:0 ~cnum:0);
  let r, w = Unix.pipe () in
  Fun.protect
    ~finally:(fun () ->
      Unix.close r;
      Unix.close w)
    (fun () ->
       Lwt_main.run (Clipboard.write_osc52 w ~tmux:false "hello");
       let buf = Bytes.create 64 in
       let n = Unix.read r buf 0 64 in
       let got = Bytes.sub_string buf ~pos:0 ~len:n in
       printfn "pipe write exact: %b" (String.equal got std_seq));
  let r2, w2 = Unix.pipe () in
  Unix.close r2;
  Unix.close w2;
  Lwt_main.run (Clipboard.write_osc52 w2 ~tmux:false "ignored");
  printfn "closed fd handled gracefully: true";
  [%expect
    {|
    base64 vectors ok: true
    standard: "\027]52;c;aGVsbG8=\007"
    tmux: "\027Ptmux;\027\027]52;c;aGVsbG8=\007\027\\"
    ascii >64KiB truncated: true
    utf8 boundary truncated cleanly: true
    file:line:col: src/foo.ml:12:4
    col 1: src/foo.ml:12:1
    col <= 0: src/foo.ml:12
    line <= 0: src/foo.ml
    empty fname: none
    blank fname: none
    pipe write exact: true
    closed fd handled gracefully: true |}]
;;
