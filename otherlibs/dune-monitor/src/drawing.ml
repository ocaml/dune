open Import

module Size = struct
  type t =
    { width : int
    ; height : int
    }

  let of_pair (width, height) = { width; height }
  let to_pair { width; height } = width, height
end

let sanitize ~preserve_newlines ~tab s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i < len
    then (
      let d = String.get_utf_8_uchar s i in
      let step = Uchar.utf_decode_length d in
      if not (Uchar.utf_decode_is_valid d)
      then Buffer.add_utf_8_uchar buf Uchar.rep
      else (
        let u = Uchar.utf_decode_uchar d in
        let code = Uchar.to_int u in
        if code = 0x09
        then Buffer.add_string buf tab
        else if code = 0x0a && preserve_newlines
        then Buffer.add_char buf '\n'
        else if code < 0x20 || (code >= 0x7f && code <= 0x9f)
        then Buffer.add_char buf ' '
        else Buffer.add_utf_8_uchar buf u);
      loop (i + step))
  in
  loop 0;
  Buffer.contents buf
;;

let sanitize_string s = sanitize ~preserve_newlines:false ~tab:" " s

let hsnap_or_leave ~width img =
  if I.width img < width then I.hsnap ~align:`Middle width img else img
;;

let vsnap_or_leave ~height img =
  if I.height img < height then I.vsnap ~align:`Middle height img else img
;;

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
  | `Dim -> A.empty
  | `Underline -> A.(st underline)
;;

let style_to_attr (t : User_message.Style.t) =
  match t with
  | Loc -> A.(st bold)
  | Error -> A.(st bold ++ fg red)
  | Warning -> A.(st bold ++ fg magenta)
  | Kwd -> A.(st bold ++ fg blue)
  | Id -> A.(st bold ++ fg yellow)
  | Prompt -> A.(st bold ++ fg green)
  | Hint -> A.(st italic ++ fg white)
  | Details -> A.(fg lightblack)
  | Ok -> A.(st italic ++ fg green)
  | Debug -> A.(st underline ++ fg lightcyan)
  | Success -> A.(st bold ++ fg green)
  | Ansi_styles l ->
    List.fold_left ~init:A.empty l ~f:(fun attr s ->
      A.(attr ++ attr_of_ansi_color_style s))
;;

let rec attr_of_user_message_style fmt t (pp : User_message.Style.t Pp.t) : unit =
  let attr = style_to_attr t in
  Notty.I.pp_attr
    attr
    (Pp.to_fmt_with_tags ~tag_handler:attr_of_user_message_style)
    fmt
    pp
;;

let sanitize_pp =
  let clean_line s = sanitize ~preserve_newlines:false ~tab:"  " s in
  let clean_text s = sanitize ~preserve_newlines:true ~tab:"  " s in
  let split_verbatim s =
    match String.split_on_char s ~sep:'\n' with
    | [ single ] -> Pp.Ast.Verbatim (clean_line single)
    | lines ->
      Pp.Ast.Concat
        (Pp.Ast.Newline, List.map lines ~f:(fun line -> Pp.Ast.Verbatim (clean_line line)))
  in
  let rec loop ast : 'a Pp.Ast.t =
    match (ast : 'a Pp.Ast.t) with
    | Nop -> Nop
    | Seq (x, y) -> Seq (loop x, loop y)
    | Concat (x, l) -> Concat (loop x, List.map ~f:loop l)
    | Box (i, x) -> Box (i, loop x)
    | Vbox (i, x) -> Vbox (i, loop x)
    | Hbox x -> Hbox (loop x)
    | Hvbox (i, x) -> Hvbox (i, loop x)
    | Hovbox (i, x) -> Hovbox (i, loop x)
    | Verbatim s -> split_verbatim s
    | Char '\t' -> Verbatim "  "
    | Char '\n' -> Newline
    | Char x ->
      let code = Char.code x in
      if code < 0x20 || code >= 0x7f then Char ' ' else Char x
    | Break (fits, breaks) -> Break (fits, breaks)
    | Newline -> Newline
    | Text s -> Text (clean_text s)
    | Tag (t, x) -> Tag (t, loop x)
  in
  fun pp -> Pp.to_ast pp |> loop |> Pp.of_ast
;;

let diagnostic_pp (diag : Dune_rpc.Private.Diagnostic.t) =
  let main = User_message.pp (Dune_rpc.Private.Diagnostic.to_user_message diag) in
  match diag.related with
  | [] -> main
  | related ->
    let related_pps =
      List.map related ~f:(fun (r : Dune_rpc.Private.Diagnostic.Related.t) ->
        User_message.pp (User_message.make ~loc:(Loc.of_lexbuf_loc r.loc) [ r.message ]))
    in
    Pp.concat ~sep:Pp.newline (main :: related_pps)
;;

let pp_to_plain_string ~margin pp =
  let buf = Buffer.create 128 in
  let fmt = Format.formatter_of_buffer buf in
  Format.pp_set_margin fmt margin;
  Pp.to_fmt fmt (Pp.map_tags pp ~f:(fun _ -> ()));
  Format.pp_print_flush fmt ();
  Buffer.contents buf
;;

let pp_to_image ~w pp =
  sanitize_pp pp
  |> Notty.I.strf ~w "%a" (Pp.to_fmt_with_tags ~tag_handler:attr_of_user_message_style)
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

let glyph ~ascii char unicode = if ascii then Uchar.of_char char else unicode

let horizontal_rule ~ascii ~attr ~w =
  I.uchar attr (glyph ~ascii '-' Unicode.horizontal_bar) w 1
;;

let border_box ~ascii ~attr image =
  let w, h = I.(width image, height image) in
  let border_element ?(width = 1) ?(height = 1) char unicode valign halign =
    I.uchar attr (glyph ~ascii char unicode) width height
    |> I.vsnap ~align:valign (h + 2)
    |> I.hsnap ~align:halign (w + 2)
  in
  let open Unicode in
  I.zcat
    [ border_element '+' box_drawings_double_down_and_right `Top `Left
    ; border_element '+' box_drawings_double_down_and_left `Top `Right
    ; border_element '+' box_drawings_double_up_and_right `Bottom `Left
    ; border_element '+' box_drawings_double_up_and_left `Bottom `Right
    ; border_element '-' box_drawings_double_horizontal ~width:w `Top `Middle
    ; border_element '-' box_drawings_double_horizontal ~width:w `Bottom `Middle
    ; border_element '|' box_drawings_double_vertical ~height:h `Middle `Left
    ; border_element '|' box_drawings_double_vertical ~height:h `Middle `Right
    ; I.pad ~l:1 ~t:1 ~r:1 ~b:1 image
    ; I.char A.empty ' ' (w + 2) (h + 2)
    ]
;;

let box_with_title ~ascii ~attr ~title ~title_attr image =
  let title =
    let joint unicode = I.uchar attr (glyph ~ascii '+' unicode) 1 1 in
    let open Unicode in
    [ joint box_drawings_vertical_single_and_left_double
    ; I.string title_attr (" " ^ sanitize_string title ^ " ")
    ; joint box_drawings_vertical_single_and_right_double
    ]
    |> I.hcat
    |> I.hsnap ~align:`Middle (I.width image + 2)
    |> I.vsnap ~align:`Top (I.height image + 2)
  in
  I.(title </> border_box ~ascii ~attr image)
;;

let centered_box ~ascii ~attr ~title ~title_attr ~size:{ Size.width; height } image =
  box_with_title ~ascii ~attr ~title ~title_attr image
  |> vsnap_or_leave ~height
  |> hsnap_or_leave ~width
;;
