open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Ansi = Stdune.Ansi_color
module Pp = Stdune.Pp

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let gen_int_edge =
  Gen.weighted_union
    [ 4.0, Gen.int_uniform_inclusive 0 0xFFFFFF
    ; 3.0, Gen.int
    ; ( 3.0
      , Gen.of_list
          [ 0; 1; 0xFF; 0x100; 0xFFFFFF; 0x1000000; -1; Int.min_value; Int.max_value ] )
    ]
;;

module Int_edge = struct
  type t = int [@@deriving sexp_of]

  let quickcheck_generator = gen_int_edge
  let quickcheck_shrinker = quickcheck_shrinker_int
end

let%quick_test ("RGB8 and RGB24 bit packing and masking" [@config quick_test_config]) =
  fun (n : Int_edge.t) (r : Int_edge.t) (g : Int_edge.t) (b : Int_edge.t) ->
  let c8 = Ansi.RGB8.of_int n in
  assert (Int.equal (Ansi.RGB8.to_int c8) (n land 0xFF));
  let c24 = Ansi.RGB24.of_int n in
  assert (Int.equal (Ansi.RGB24.to_int c24) (n land 0xFFFFFF));
  let made = Ansi.RGB24.make ~red:r ~green:g ~blue:b in
  assert (Int.equal (Ansi.RGB24.red made) (r land 0xFF));
  assert (Int.equal (Ansi.RGB24.green made) (g land 0xFF));
  assert (Int.equal (Ansi.RGB24.blue made) (b land 0xFF));
  let rebuilt =
    Ansi.RGB24.make
      ~red:(Ansi.RGB24.red c24)
      ~green:(Ansi.RGB24.green c24)
      ~blue:(Ansi.RGB24.blue c24)
  in
  assert (Int.equal (Ansi.RGB24.to_int rebuilt) (Ansi.RGB24.to_int c24))
;;

let gen_style ~include_defaults : Ansi.Style.t Gen.t =
  let basic_fg : Ansi.Style.t list =
    [ `Fg_black
    ; `Fg_red
    ; `Fg_green
    ; `Fg_yellow
    ; `Fg_blue
    ; `Fg_magenta
    ; `Fg_cyan
    ; `Fg_white
    ; `Fg_bright_black
    ; `Fg_bright_red
    ; `Fg_bright_green
    ; `Fg_bright_yellow
    ; `Fg_bright_blue
    ; `Fg_bright_magenta
    ; `Fg_bright_cyan
    ; `Fg_bright_white
    ]
  in
  let basic_bg : Ansi.Style.t list =
    [ `Bg_black
    ; `Bg_red
    ; `Bg_green
    ; `Bg_yellow
    ; `Bg_blue
    ; `Bg_magenta
    ; `Bg_cyan
    ; `Bg_white
    ; `Bg_bright_black
    ; `Bg_bright_red
    ; `Bg_bright_green
    ; `Bg_bright_yellow
    ; `Bg_bright_blue
    ; `Bg_bright_magenta
    ; `Bg_bright_cyan
    ; `Bg_bright_white
    ]
  in
  let attrs : Ansi.Style.t list = [ `Bold; `Dim; `Italic; `Underline ] in
  let defaults : Ansi.Style.t list =
    if include_defaults then [ `Fg_default; `Bg_default ] else []
  in
  let gen_chan =
    Gen.weighted_union
      [ 3.0, Gen.of_list [ 0; 1; 127; 255 ]; 2.0, Gen.int_uniform_inclusive 0 255 ]
  in
  let gen_rgb8 = Gen.map gen_chan ~f:Ansi.RGB8.of_int in
  let gen_rgb24 =
    let* red = gen_chan in
    let* green = gen_chan in
    let+ blue = gen_chan in
    Ansi.RGB24.make ~red ~green ~blue
  in
  Gen.weighted_union
    ([ 3.0, Gen.of_list basic_fg
     ; 3.0, Gen.of_list basic_bg
     ; 2.0, Gen.of_list attrs
     ; 2.0, Gen.map gen_rgb8 ~f:(fun c -> `Fg_8_bit_color c)
     ; 2.0, Gen.map gen_rgb8 ~f:(fun c -> `Bg_8_bit_color c)
     ; 2.0, Gen.map gen_rgb24 ~f:(fun c -> `Fg_24_bit_color c)
     ; 2.0, Gen.map gen_rgb24 ~f:(fun c -> `Bg_24_bit_color c)
     ]
     @ if List.is_empty defaults then [] else [ 2.0, Gen.of_list defaults ])
;;

module Style_case = struct
  type t = Ansi.Style.t

  let sexp_of_t s = Sexp.Atom (Dyn.to_string (Ansi.Style.to_dyn s))
  let quickcheck_generator = gen_style ~include_defaults:true
  let quickcheck_shrinker = Shrink.atomic
end

let%quick_test ("Ansi_color.Style.compare is a total order" [@config quick_test_config]) =
  fun (a : Style_case.t) (b : Style_case.t) (c : Style_case.t) ->
  assert (Stdune.Ordering.is_eq (Ansi.Style.compare a a));
  let cmp_ab = Ansi.Style.compare a b in
  assert (Stdune.Ordering.equal cmp_ab (Stdune.Ordering.reverse Ansi.Style.compare b a));
  let cmp_bc = Ansi.Style.compare b c in
  let cmp_ac = Ansi.Style.compare a c in
  (match cmp_ab, cmp_bc with
   | (Lt | Eq), (Lt | Eq) ->
     assert (
       match cmp_ab, cmp_bc, cmp_ac with
       | Eq, Eq, Eq -> true
       | _, _, Lt -> true
       | _ -> false)
   | _ -> ());
  assert (
    Bool.equal
      (Stdune.Ordering.is_eq cmp_ab)
      (Dyn.equal (Ansi.Style.to_dyn a) (Ansi.Style.to_dyn b)))
;;

module Style_list = struct
  type t = Ansi.Style.t list

  let sexp_of_t xs =
    Sexp.List (List.map xs ~f:(fun s -> Sexp.Atom (Dyn.to_string (Ansi.Style.to_dyn s))))
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 1 6 in
    Gen.list_with_length ~length:n (gen_style ~include_defaults:true)
  ;;

  let quickcheck_shrinker =
    quickcheck_shrinker_list Shrink.atomic
    |> Shrink.filter ~f:(fun xs -> not (List.is_empty xs))
  ;;
end

let extract_tagged_text pp =
  let rec collect active = function
    | Pp.Ast.Verbatim s -> [ active, s ]
    | Pp.Ast.Tag (styles, x) -> collect styles x
    | Pp.Ast.Seq (a, b) -> collect active a @ collect active b
    | Pp.Ast.Vbox (_, x)
    | Pp.Ast.Box (_, x)
    | Pp.Ast.Hbox x
    | Pp.Ast.Hvbox (_, x)
    | Pp.Ast.Hovbox (_, x) -> collect active x
    | Pp.Ast.Concat (_, xs) -> List.concat_map xs ~f:(collect active)
    | _ -> []
  in
  collect [] (Pp.to_ast pp)
;;

let is_fg = function
  | `Fg_black
  | `Fg_red
  | `Fg_green
  | `Fg_yellow
  | `Fg_blue
  | `Fg_magenta
  | `Fg_cyan
  | `Fg_white
  | `Fg_bright_black
  | `Fg_bright_red
  | `Fg_bright_green
  | `Fg_bright_yellow
  | `Fg_bright_blue
  | `Fg_bright_magenta
  | `Fg_bright_cyan
  | `Fg_bright_white
  | `Fg_8_bit_color _
  | `Fg_24_bit_color _
  | `Fg_default -> true
  | _ -> false
;;

let is_bg = function
  | `Bg_black
  | `Bg_red
  | `Bg_green
  | `Bg_yellow
  | `Bg_blue
  | `Bg_magenta
  | `Bg_cyan
  | `Bg_white
  | `Bg_bright_black
  | `Bg_bright_red
  | `Bg_bright_green
  | `Bg_bright_yellow
  | `Bg_bright_blue
  | `Bg_bright_magenta
  | `Bg_bright_cyan
  | `Bg_bright_white
  | `Bg_8_bit_color _
  | `Bg_24_bit_color _
  | `Bg_default -> true
  | _ -> false
;;

let escape_sequence_no_reset styles =
  let s = Ansi.Style.escape_sequence styles in
  match String.chop_prefix s ~prefix:"\027[0;" with
  | Some rest -> "\027[" ^ rest
  | None -> ""
;;

let%quick_test
    ("Style.escape_sequence and Ansi_color.parse round trip across lines and defaults"
     [@config quick_test_config])
  =
  fun (styles1 : Style_list.t) (styles2 : Style_list.t) ->
  let text =
    Ansi.Style.escape_sequence styles1
    ^ "line1\nline2\n"
    ^ escape_sequence_no_reset styles2
    ^ "line3\n"
    ^ Ansi.Style.escape_sequence styles2
    ^ "line4\027[0m"
  in
  assert (String.equal (Ansi.strip text) "line1\nline2\nline3\nline4");
  let parsed = Ansi.parse text in
  let items = extract_tagged_text parsed in
  let apply_styles acc styles =
    List.fold styles ~init:acc ~f:(fun acc s ->
      match s with
      | `Fg_default -> List.filter acc ~f:(fun x -> not (is_fg x))
      | `Bg_default -> List.filter acc ~f:(fun x -> not (is_bg x))
      | s -> s :: acc)
  in
  let style_eq a b = Stdune.Ordering.is_eq (Ansi.Style.compare a b) in
  let exp1 = apply_styles [] styles1 |> List.rev in
  let exp3 = apply_styles (List.rev exp1) styles2 |> List.rev in
  let exp4 = apply_styles [] styles2 |> List.rev in
  match items with
  | [ (s1, "line1"); (s2, "line2"); (s3, "line3"); (s4, "line4") ] ->
    assert (List.equal style_eq s1 exp1);
    assert (List.equal style_eq s2 exp1);
    assert (List.equal style_eq s3 exp3);
    assert (List.equal style_eq s4 exp4)
  | _ -> assert false
;;

module Ansi_text = struct
  type t = string [@@deriving sexp_of]

  let gen_chunk =
    Gen.weighted_union
      [ 4.0, Gen.of_list [ "abc"; " "; "x"; "0"; "m"; "K"; "\n"; "\r\n" ]
      ; ( 4.0
        , Gen.map (gen_style ~include_defaults:true) ~f:(fun s ->
            Ansi.Style.escape_sequence [ s ]) )
      ; ( 3.0
        , Gen.of_list
            [ "\027[0m"
            ; "\027[m"
            ; "\027[;m"
            ; "\027[K"
            ; "\027[2K"
            ; "\027[31;1;4m"
            ; "\027[38;5;200m"
            ; "\027[48;2;10;20;30m"
            ; "\027[999m"
            ; "\027[99999999999999999999m"
            ; "\027[38;5;m"
            ; "\027[38;2;1;2m"
            ; "\027"
            ; "\027["
            ; "\027[31"
            ; "\027[31oops"
            ; "\027[31oopsm"
            ] )
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 16 in
    Gen.list_with_length ~length:n gen_chunk |> Gen.map ~f:String.concat
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let ref_strip s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len
    then Buffer.contents buf
    else if Char.equal s.[i] '\027' && i + 1 < len && Char.equal s.[i + 1] '['
    then (
      let rec skip j =
        if j >= len
        then (
          Buffer.add_substring buf s ~pos:i ~len:(len - i);
          Buffer.contents buf)
        else (
          match s.[j] with
          | '0' .. '9' | ';' -> skip (j + 1)
          | 'm' | 'K' -> loop (j + 1)
          | _ ->
            Buffer.add_char buf s.[i];
            loop (i + 1))
      in
      skip (i + 2))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0
;;

let render_plain pp =
  let buf = Buffer.create 32 in
  let ppf = Stdlib.Format.formatter_of_buffer buf in
  Stdlib.Format.pp_set_margin ppf Stdlib.Format.pp_infinity;
  Pp.to_fmt ppf pp;
  Stdlib.Format.pp_print_flush ppf ();
  Buffer.contents buf
;;

let render_styled pp =
  let buf = Buffer.create 32 in
  let ppf = Stdlib.Format.formatter_of_buffer buf in
  Stdlib.Format.pp_set_margin ppf Stdlib.Format.pp_infinity;
  Stdune.Staged.unstage (Ansi.make_printer (lazy true) ppf) pp;
  Buffer.contents buf
;;

let%quick_test
    ("Ansi_color.strip matches reference and agrees with parse"
     [@config quick_test_config])
  =
  fun (text : Ansi_text.t) ->
  let stripped = Ansi.strip text in
  assert (String.equal stripped (ref_strip text));
  if not (String.contains text '\027') then assert (phys_equal stripped text);
  let parsed = Ansi.parse text in
  let expected_plain =
    Stdune.String.split_lines text |> List.map ~f:ref_strip |> String.concat ~sep:"\n"
  in
  assert (String.equal (render_plain parsed) expected_plain);
  if String.equal (ref_strip expected_plain) expected_plain
  then assert (String.equal (ref_strip (render_styled parsed)) expected_plain)
;;
