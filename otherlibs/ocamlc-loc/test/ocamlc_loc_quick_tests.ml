open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

module Noisy_output = struct
  type t = string [@@deriving sexp_of]

  let gen_line =
    Gen.weighted_union
      [ ( 4.0
        , Gen.of_list
            [ "File \"foo.ml\", line 1, characters 0-5:"
            ; "File \"a/b.ml\", lines 2-10, characters 3-9:"
            ; "File \"a.ml\", line 1, characters 10-2:"
            ; "File \"a.ml\", line 1:"
            ; "File \"\", line 0, characters 0-0:"
            ; "File \"bad\", line 99999999999999999999999:"
            ; "File \"multi\nline.ml\", line 99999999999999999999999:"
            ; "File \"bad\", lines 1-99999999999999999999999:"
            ; "File \"bad\", line 1, characters 0-99999999999999999999999:"
            ; "Error: syntax error"
            ; "Error (warning 32 [unused-value-declaration]): unused"
            ; "Error (warning 99999999999999999999999 [x]): overflow"
            ; "Error (alert deprecated): bad"
            ; "Warning 26 [unused-var]: unused variable x."
            ; "Warning 99999999999999999999999 [unused-var]: overflow"
            ; "Alert deprecated: do not use"
            ; "1 | let x = 1"
            ; "    ^^^^^"
            ; "  indented continuation"
            ; "  File \"rel.ml\", line 3, characters 1-2: inline msg"
            ; "    Expected definition"
            ; ""
            ] )
      ; 2.0, Gen.string
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 12 in
    let* crlf = Gen.bool in
    let sep = if crlf then "\r\n" else "\n" in
    Gen.list_with_length ~length:n gen_line |> Gen.map ~f:(String.concat ~sep)
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Ocamlc_loc.parse and parse_raw never crash on noisy input"
     [@config quick_test_config])
  =
  fun (text : Noisy_output.t) ->
  ignore (Ocamlc_loc.parse_raw text : _ list);
  ignore (Ocamlc_loc.parse text : Ocamlc_loc.report list)
;;

module Structured_report = struct
  type item =
    { report : Ocamlc_loc.report
    ; with_excerpt : bool
    ; inline_related : bool
    }

  type t = item list

  let sexp_of_t items =
    Sexp.List
      (List.map items ~f:(fun { report; with_excerpt; inline_related } ->
         Sexp.List
           [ Sexp.Atom (Dyn.to_string (Ocamlc_loc.dyn_of_report report))
           ; Bool.sexp_of_t with_excerpt
           ; Bool.sexp_of_t inline_related
           ]))
  ;;

  let gen_path = Gen.of_list [ "a.ml"; "src/foo.ml"; "dir/bar_baz.mli"; "x.ml" ]

  let gen_loc =
    let* path = gen_path in
    let* lines =
      Gen.weighted_union
        [ ( 3.0
          , let+ l = Gen.int_uniform_inclusive 1 500 in
            Ocamlc_loc.Single l )
        ; ( 2.0
          , let* l1 = Gen.int_uniform_inclusive 1 500 in
            let+ delta = Gen.int_uniform_inclusive 1 50 in
            Ocamlc_loc.Range (l1, l1 + delta) )
        ]
    in
    let+ chars =
      Gen.option
        (let* c1 = Gen.int_uniform_inclusive 0 100 in
         let* inverted =
           Gen.weighted_union [ 4.0, Gen.return false; 1.0, Gen.return true ]
         in
         let+ delta = Gen.int_uniform_inclusive 0 40 in
         if inverted then c1 + delta, c1 else c1, c1 + delta)
    in
    { Ocamlc_loc.path; lines; chars }
  ;;

  let gen_code =
    let* code = Gen.int_uniform_inclusive 1 70 in
    let+ name =
      Gen.of_list [ "unused-var"; "partial-match"; "fragile-match"; "deprecated" ]
    in
    { Ocamlc_loc.code; name }
  ;;

  let gen_severity =
    Gen.weighted_union
      [ 3.0, Gen.return (Ocamlc_loc.Error None)
      ; 2.0, Gen.map gen_code ~f:(fun c -> Ocamlc_loc.Error (Some (Code c)))
      ; 2.0, Gen.map gen_code ~f:(fun c -> Ocamlc_loc.Warning c)
      ; ( 2.0
        , let* name = Gen.of_list [ "deprecated"; "unstable"; "internal" ] in
          let+ source = Gen.of_list [ "A.f"; "M.bar"; "module Foo" ] in
          Ocamlc_loc.Alert { name; source } )
      ; ( 1.0
        , let+ alert = Gen.of_list [ "deprecated"; "foobar"; "unstable" ] in
          Ocamlc_loc.Error (Some (Alert alert)) )
      ]
  ;;

  let gen_msg_line =
    Gen.of_list
      [ "This expression has type int"
      ; "but an expression was expected of type string"
      ; "unused variable x."
      ; "Unbound value foo"
      ]
  ;;

  let gen_item =
    let* loc = gen_loc in
    let* severity = gen_severity in
    let* n_lines = Gen.int_uniform_inclusive 1 3 in
    let* msg_lines = Gen.list_with_length ~length:n_lines gen_msg_line in
    let* related =
      let* n_rel = Gen.int_uniform_inclusive 0 2 in
      Gen.list_with_length
        ~length:n_rel
        (let* rloc = gen_loc in
         let+ rmsg = gen_msg_line in
         rloc, rmsg)
    in
    let* with_excerpt = Gen.bool in
    let+ inline_related = Gen.bool in
    let report =
      { Ocamlc_loc.loc; severity; message = String.concat ~sep:"\n" msg_lines; related }
    in
    { report; with_excerpt; inline_related }
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 4 in
    Gen.list_with_length ~length:n gen_item
  ;;

  let quickcheck_shrinker : t Shrink.t = quickcheck_shrinker_list Shrink.atomic
end

let format_loc { Ocamlc_loc.path; lines; chars } =
  let line_str =
    match lines with
    | Single l -> Printf.sprintf "line %d" l
    | Range (a, b) -> Printf.sprintf "lines %d-%d" a b
  in
  let char_str =
    match chars with
    | None -> ""
    | Some (a, b) -> Printf.sprintf ", characters %d-%d" a b
  in
  Printf.sprintf "File \"%s\", %s%s:" path line_str char_str
;;

let format_item ~sep { Structured_report.report; with_excerpt; inline_related } =
  let { Ocamlc_loc.loc; severity; message; related } = report in
  let msg_lines = String.split_lines message in
  let excerpt = if with_excerpt then [ "1 | let x = 1"; "    ^^^^^^^^^" ] else [] in
  let body =
    match severity with
    | Alert { name; source } ->
      String.concat ~sep (Printf.sprintf "Alert %s: %s" name source :: msg_lines)
    | Error None ->
      (match msg_lines with
       | [] -> "Error: "
       | first :: rest ->
         let pad = String.make (String.length "Error: ") ' ' in
         String.concat ~sep (("Error: " ^ first) :: List.map rest ~f:(fun l -> pad ^ l)))
    | _ ->
      let sev_prefix =
        match severity with
        | Error (Some (Code { code; name })) ->
          Printf.sprintf "Error (warning %d [%s]): " code name
        | Error (Some (Alert s)) -> Printf.sprintf "Error (alert %s): " s
        | Warning { code; name } -> Printf.sprintf "Warning %d [%s]: " code name
        | Error None | Alert _ -> assert false
      in
      (match msg_lines with
       | [] -> sev_prefix
       | first :: rest -> String.concat ~sep ((sev_prefix ^ first) :: rest))
  in
  let rel_lines =
    List.map related ~f:(fun (rloc, rmsg) ->
      if inline_related
      then Printf.sprintf "  %s %s" (format_loc rloc) rmsg
      else Printf.sprintf "  %s%s    %s" (format_loc rloc) sep rmsg)
  in
  String.concat ~sep ((format_loc loc :: excerpt) @ (body :: rel_lines))
;;

let%quick_test
    ("Ocamlc_loc.parse round-trips formatted reports with excerpts and inline related"
     [@config quick_test_config])
  =
  fun (items : Structured_report.t) ->
  let sep = "\n" in
  let text = List.map items ~f:(format_item ~sep) |> String.concat ~sep in
  let parsed = Ocamlc_loc.parse text in
  let expected = List.map items ~f:(fun it -> it.report) in
  assert (
    List.equal
      (fun a b -> Dyn.equal (Ocamlc_loc.dyn_of_report a) (Ocamlc_loc.dyn_of_report b))
      parsed
      expected);
  (* parse_raw must emit at least one Loc token per report *)
  let raw = Ocamlc_loc.parse_raw text in
  let raw_loc_count =
    List.count raw ~f:(function
      | `Loc _ -> true
      | `Message _ -> false)
  in
  let expected_locs =
    List.fold expected ~init:0 ~f:(fun acc r -> acc + 1 + List.length r.related)
  in
  assert (Int.equal raw_loc_count expected_locs)
;;
