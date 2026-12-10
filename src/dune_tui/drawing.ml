open Import

let attr_of_ansi_color_rgb8 (c : Ansi_color.RGB8.t) =
  match Ansi_color.RGB8.to_int c with
  | 0 -> A.black
  | 1 -> A.red
  | 2 -> A.green
  | 3 -> A.yellow
  | 4 -> A.blue
  | 5 -> A.magenta
  | 6 -> A.cyan
  | 7 -> A.white
  | 8 -> A.lightblack
  | 9 -> A.lightred
  | 10 -> A.lightgreen
  | 11 -> A.lightyellow
  | 12 -> A.lightblue
  | 13 -> A.lightmagenta
  | 14 -> A.lightcyan
  | 15 -> A.lightwhite
  | i when i <= 231 ->
    let i = i - 16 in
    let r = i / 36 in
    let g = i / 6 mod 6 in
    let b = i mod 6 in
    A.rgb ~r ~g ~b
  | i when i <= 255 -> A.gray (i - 232)
  | i -> Code_error.raise "invalid 8-bit color" [ "value", Dyn.int i ]
;;

let attr_of_ansi_color_rgb24 (c : Ansi_color.RGB24.t) =
  A.rgb_888
    ~r:(Ansi_color.RGB24.red c)
    ~g:(Ansi_color.RGB24.green c)
    ~b:(Ansi_color.RGB24.blue c)
;;

let attr_of_ansi_color_style (s : Ansi_color.Style.t) =
  match s with
  | `Fg_black -> A.(fg black)
  | `Fg_red -> A.(fg red)
  | `Fg_green -> A.(fg green)
  | `Fg_yellow -> A.(fg yellow)
  | `Fg_blue -> A.(fg blue)
  | `Fg_magenta -> A.(fg magenta)
  | `Fg_cyan -> A.(fg cyan)
  | `Fg_white -> A.(fg white)
  | `Fg_default -> A.empty
  | `Fg_bright_black -> A.(fg lightblack)
  | `Fg_bright_red -> A.(fg lightred)
  | `Fg_bright_green -> A.(fg lightgreen)
  | `Fg_bright_yellow -> A.(fg lightyellow)
  | `Fg_bright_blue -> A.(fg lightblue)
  | `Fg_bright_magenta -> A.(fg lightmagenta)
  | `Fg_bright_cyan -> A.(fg lightcyan)
  | `Fg_bright_white -> A.(fg lightwhite)
  | `Fg_8_bit_color c -> A.fg (attr_of_ansi_color_rgb8 c)
  | `Fg_24_bit_color c -> A.fg (attr_of_ansi_color_rgb24 c)
  | `Bg_black -> A.(bg black)
  | `Bg_red -> A.(bg red)
  | `Bg_green -> A.(bg green)
  | `Bg_yellow -> A.(bg yellow)
  | `Bg_blue -> A.(bg blue)
  | `Bg_magenta -> A.(bg magenta)
  | `Bg_cyan -> A.(bg cyan)
  | `Bg_white -> A.(bg white)
  | `Bg_default -> A.empty
  | `Bg_bright_black -> A.(bg lightblack)
  | `Bg_bright_red -> A.(bg lightred)
  | `Bg_bright_green -> A.(bg lightgreen)
  | `Bg_bright_yellow -> A.(bg lightyellow)
  | `Bg_bright_blue -> A.(bg lightblue)
  | `Bg_bright_magenta -> A.(bg lightmagenta)
  | `Bg_bright_cyan -> A.(bg lightcyan)
  | `Bg_bright_white -> A.(bg lightwhite)
  | `Bg_8_bit_color c -> A.bg (attr_of_ansi_color_rgb8 c)
  | `Bg_24_bit_color c -> A.bg (attr_of_ansi_color_rgb24 c)
  | `Bold -> A.(st bold)
  | `Italic -> A.(st italic)
  | `Dim -> A.(st dim)
  | `Underline -> A.(st underline)
;;

let attr_of_style (t : User_message.Style.t) =
  match t with
  | Loc -> A.(st bold)
  | Error -> A.(st bold ++ fg red)
  | Warning -> A.(st bold ++ fg magenta)
  | Kwd -> A.(st bold ++ fg blue)
  | Id -> A.(st bold ++ fg yellow)
  | Prompt -> A.(st bold ++ fg green)
  | Hint -> A.(st italic ++ fg white)
  | Details -> A.(st dim ++ fg white)
  | Ok -> A.(st italic ++ fg green)
  | Debug -> A.(st underline ++ fg lightcyan)
  | Success -> A.(st bold ++ fg green)
  | Ansi_styles l ->
    List.fold_left ~init:A.empty l ~f:(fun attr s ->
      A.(attr ++ attr_of_ansi_color_style s))
;;

let is_control_uchar u =
  let code = Uchar.to_int u in
  code < 0x20 || (code >= 0x7f && code <= 0x9f)
;;

let sanitize_string ~preserve_newline ~expand_tab s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len
    then Buffer.contents buf
    else (
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      if Uchar.utf_decode_is_valid d
      then (
        let u = Uchar.utf_decode_uchar d in
        let code = Uchar.to_int u in
        if expand_tab && code = Char.code '\t'
        then Buffer.add_string buf "  "
        else if preserve_newline && code = Char.code '\n'
        then Buffer.add_char buf '\n'
        else if is_control_uchar u
        then Buffer.add_char buf ' '
        else Buffer.add_utf_8_uchar buf u)
      else Buffer.add_utf_8_uchar buf Uchar.rep;
      loop (i + n))
  in
  loop 0
;;

let sanitize_pp =
  let sanitize_verbatim = sanitize_string ~preserve_newline:true ~expand_tab:true in
  let sanitize_char c =
    match c with
    | '\t' -> Pp.Ast.Verbatim "  "
    | '\n' -> Char '\n'
    | c when Char.code c < 0x20 || Char.code c = 0x7f -> Char ' '
    | c -> Char c
  in
  let rec sanitize_ast ast : 'a Pp.Ast.t =
    match (ast : 'a Pp.Ast.t) with
    | Nop -> Nop
    | Seq (x, y) -> Seq (sanitize_ast x, sanitize_ast y)
    | Concat (x, l) -> Concat (sanitize_ast x, List.map ~f:sanitize_ast l)
    | Box (i, x) -> Box (i, sanitize_ast x)
    | Vbox (i, x) -> Vbox (i, sanitize_ast x)
    | Hbox x -> Hbox (sanitize_ast x)
    | Hvbox (i, x) -> Hvbox (i, sanitize_ast x)
    | Hovbox (i, x) -> Hovbox (i, sanitize_ast x)
    | Verbatim s -> Verbatim (sanitize_verbatim s)
    | Char c -> sanitize_char c
    | Break (fits, breaks) -> Break (fits, breaks)
    | Newline -> Newline
    | Text s -> Text (sanitize_verbatim s)
    | Tag (t, x) -> Tag (t, sanitize_ast x)
  in
  fun pp -> Pp.to_ast pp |> sanitize_ast |> Pp.of_ast
;;

let sanitize_string s = sanitize_string ~preserve_newline:false ~expand_tab:false s

let hsnap_or_leave ~width img =
  if I.width img < width then I.hsnap ~align:`Middle width img else img
;;

let pp_to_image ~w pp =
  let rec tag_handler fmt t pp =
    let attr = attr_of_style t in
    Notty.I.pp_attr attr (Pp.to_fmt_with_tags ~tag_handler) fmt pp
  in
  sanitize_pp pp |> Notty.I.strf ~w "%a" (Pp.to_fmt_with_tags ~tag_handler)
;;

module Unicode = struct
  let horizontal_bar = Uchar.of_int 0x2015
  let box_drawings_double_horizontal = Uchar.of_int 0x2550
  let box_drawings_double_vertical = Uchar.of_int 0x2551
  let box_drawings_double_down_and_right = Uchar.of_int 0x2554
  let box_drawings_double_down_and_left = Uchar.of_int 0x2557
  let box_drawings_double_up_and_right = Uchar.of_int 0x255A
  let box_drawings_double_up_and_left = Uchar.of_int 0x255D
  let box_drawings_vertical_single_and_right_double = Uchar.of_int 0x255E
  let box_drawings_vertical_single_and_left_double = Uchar.of_int 0x2561
end

let horizontal_rule ~attr ~w = I.uchar attr Unicode.horizontal_bar w 1

let border_box ~attr image =
  let w, h = I.(width image, height image) in
  let border_element ?(width = 1) ?(height = 1) uchar valign halign =
    I.uchar attr uchar width height
    |> I.vsnap ~align:valign (h + 2)
    |> I.hsnap ~align:halign (w + 2)
  in
  I.zcat
    [ border_element Unicode.box_drawings_double_down_and_right `Top `Left
    ; border_element Unicode.box_drawings_double_down_and_left `Top `Right
    ; border_element Unicode.box_drawings_double_up_and_right `Bottom `Left
    ; border_element Unicode.box_drawings_double_up_and_left `Bottom `Right
    ; border_element Unicode.box_drawings_double_horizontal ~width:w `Top `Middle
    ; border_element Unicode.box_drawings_double_horizontal ~width:w `Bottom `Middle
    ; border_element Unicode.box_drawings_double_vertical ~height:h `Middle `Left
    ; border_element Unicode.box_drawings_double_vertical ~height:h `Middle `Right
    ; I.pad ~l:1 ~t:1 ~r:1 ~b:1 image
    ; I.char A.empty ' ' (w + 2) (h + 2)
    ]
;;

let box_with_title ~attr ~title ~title_attr image =
  let title =
    [ I.uchar attr Unicode.box_drawings_vertical_single_and_left_double 1 1
    ; I.string title_attr (" " ^ title ^ " ")
    ; I.uchar attr Unicode.box_drawings_vertical_single_and_right_double 1 1
    ]
    |> I.hcat
    |> I.hsnap ~align:`Middle (I.width image + 2)
    |> I.vsnap ~align:`Top (I.height image + 2)
  in
  I.(title </> border_box ~attr image)
;;
