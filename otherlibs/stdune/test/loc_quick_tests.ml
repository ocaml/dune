open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module SLoc = Stdune.Loc
module SLexbuf = Stdune.Lexbuf
module Compact_position = Stdune.For_tests.Compact_position

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 4_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let gen_coord =
  Gen.weighted_union
    [ 4.0, Gen.of_list [ 0; 1; 2; -1; -100 ]
    ; 3.0, Gen.int_uniform_inclusive 0 200
    ; ( 4.0
      , Gen.of_list
          [ (1 lsl 15) - 2
          ; (1 lsl 15) - 1
          ; 1 lsl 15
          ; (1 lsl 15) + 1
          ; (1 lsl 20) - 1
          ; 1 lsl 20
          ; (1 lsl 21) - 2
          ; (1 lsl 21) - 1
          ; 1 lsl 21
          ; (1 lsl 21) + 1
          ; 1 lsl 30
          ; Int.max_value
          ; Int.min_value
          ] )
    ; 2.0, Gen.int_uniform_inclusive 0 ((1 lsl 15) - 1)
    ; 2.0, Gen.int_uniform_inclusive 0 ((1 lsl 21) - 1)
    ]
;;

let gen_fname =
  Gen.weighted_union
    [ 4.0, Gen.of_list [ ""; "<none>"; "a.ml"; "b.ml"; "dir/dune" ]
    ; 1.0, Gen.string_non_empty
    ]
;;

module Pos_case = struct
  type t =
    { fname : string
    ; lnum : int
    ; bol : int
    ; cnum : int
    }
  [@@deriving sexp_of]

  let to_lexing { fname; lnum; bol; cnum } : Lexing.position =
    { pos_fname = fname; pos_lnum = lnum; pos_bol = bol; pos_cnum = cnum }
  ;;

  let quickcheck_generator =
    Gen.weighted_union
      [ ( 1.0
        , let+ fname = gen_fname in
          { fname; lnum = 1; bol = 0; cnum = 0 } )
      ; ( 4.0
        , let* fname = gen_fname in
          let* lnum = gen_coord in
          let* bol = gen_coord in
          let+ cnum = gen_coord in
          { fname; lnum; bol; cnum } )
      ]
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { fname; lnum; bol; cnum } ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.map
               (Shrink.shrink quickcheck_shrinker_string fname)
               ~f:(fun fname -> { fname; lnum; bol; cnum })
           ; Sequence.map (Shrink.shrink quickcheck_shrinker_int lnum) ~f:(fun lnum ->
               { fname; lnum; bol; cnum })
           ; Sequence.map (Shrink.shrink quickcheck_shrinker_int bol) ~f:(fun bol ->
               { fname; lnum; bol; cnum })
           ; Sequence.map (Shrink.shrink quickcheck_shrinker_int cnum) ~f:(fun cnum ->
               { fname; lnum; bol; cnum })
           ]))
  ;;
end

module Loc_case = struct
  type t =
    { start : Pos_case.t
    ; stop : Pos_case.t
    }
  [@@deriving sexp_of]

  let to_lexbuf_loc { start; stop } : SLexbuf.Loc.t =
    { start = Pos_case.to_lexing start; stop = Pos_case.to_lexing stop }
  ;;

  let quickcheck_generator =
    let gen_same_line =
      let* start = Pos_case.quickcheck_generator in
      let+ stop_cnum = gen_coord in
      { start; stop = { start with cnum = stop_cnum } }
    in
    let gen_same_file =
      let* start = Pos_case.quickcheck_generator in
      let* lnum = gen_coord in
      let* bol = gen_coord in
      let+ cnum = gen_coord in
      { start; stop = { fname = start.fname; lnum; bol; cnum } }
    in
    let gen_any =
      let* start = Pos_case.quickcheck_generator in
      let+ stop = Pos_case.quickcheck_generator in
      { start; stop }
    in
    Gen.weighted_union [ 4.0, gen_same_line; 4.0, gen_same_file; 2.0, gen_any ]
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { start; stop } ->
      Sequence.append
        (Sequence.map (Shrink.shrink Pos_case.quickcheck_shrinker start) ~f:(fun start ->
           { start; stop }))
        (Sequence.map (Shrink.shrink Pos_case.quickcheck_shrinker stop) ~f:(fun stop ->
           { start; stop })))
  ;;
end

let%quick_test ("Compact_position round trip and bounds" [@config quick_test_config]) =
  fun (pos_case : Pos_case.t) ->
  if Stdlib.Sys.int_size = 63
  then (
    let pos = Pos_case.to_lexing pos_case in
    let fits =
      let ok x = x >= 0 && x < 1 lsl 21 in
      ok pos.pos_bol && ok pos.pos_lnum && ok pos.pos_cnum
    in
    assert (Bool.equal (Compact_position.For_tests.small_enough pos) fits);
    if fits
    then (
      let packed = Compact_position.of_position pos in
      assert (Int.equal (Compact_position.bol packed) pos.pos_bol);
      assert (Int.equal (Compact_position.lnum packed) pos.pos_lnum);
      assert (Int.equal (Compact_position.cnum packed) pos.pos_cnum);
      let roundtrip = Compact_position.to_position packed ~fname:pos.pos_fname in
      assert (SLexbuf.Position.equal roundtrip pos)))
;;

let%quick_test ("Compact_position.of_loc round trip" [@config quick_test_config]) =
  fun (loc_case : Loc_case.t) ->
  let loc = Loc_case.to_lexbuf_loc loc_case in
  let same_line_fits =
    let ok15 x = x >= 0 && x < 1 lsl 15 in
    Stdlib.Sys.int_size = 63
    && String.equal loc.start.pos_fname loc.stop.pos_fname
    && Int.equal loc.start.pos_bol loc.stop.pos_bol
    && Int.equal loc.start.pos_lnum loc.stop.pos_lnum
    && ok15 loc.start.pos_bol
    && ok15 loc.start.pos_lnum
    && ok15 loc.start.pos_cnum
    && ok15 loc.stop.pos_cnum
  in
  match Compact_position.of_loc loc with
  | Loc_does_not_fit ->
    assert (not same_line_fits);
    if Stdlib.Sys.int_size = 63 && String.equal loc.start.pos_fname loc.stop.pos_fname
    then
      assert (
        not
          (Compact_position.For_tests.small_enough loc.start
           && Compact_position.For_tests.small_enough loc.stop))
  | Loc { start; stop } ->
    assert (not same_line_fits);
    let fname = loc.start.pos_fname in
    assert (String.equal fname loc.stop.pos_fname);
    assert (SLexbuf.Position.equal (Compact_position.to_position start ~fname) loc.start);
    assert (SLexbuf.Position.equal (Compact_position.to_position stop ~fname) loc.stop)
  | Same_line packed ->
    assert same_line_fits;
    let fname = loc.start.pos_fname in
    assert (String.equal fname loc.stop.pos_fname);
    assert (Int.equal (Compact_position.Same_line_loc.bol packed) loc.start.pos_bol);
    assert (Int.equal (Compact_position.Same_line_loc.lnum packed) loc.start.pos_lnum);
    assert (
      Int.equal (Compact_position.Same_line_loc.start_cnum packed) loc.start.pos_cnum);
    assert (Int.equal (Compact_position.Same_line_loc.stop_cnum packed) loc.stop.pos_cnum);
    assert (
      SLexbuf.Position.equal
        (Compact_position.Same_line_loc.start packed ~fname)
        loc.start);
    assert (
      SLexbuf.Position.equal (Compact_position.Same_line_loc.stop packed ~fname) loc.stop);
    assert (SLexbuf.Loc.equal (Compact_position.Same_line_loc.to_loc packed ~fname) loc)
;;

let assert_loc_canonical loc expected_lexbuf =
  assert (SLexbuf.Loc.equal (SLoc.to_lexbuf_loc loc) expected_lexbuf);
  assert (SLexbuf.Position.equal (SLoc.start loc) expected_lexbuf.start);
  assert (SLexbuf.Position.equal (SLoc.stop loc) expected_lexbuf.stop);
  assert (Int.equal (SLoc.start_pos_cnum loc) expected_lexbuf.start.pos_cnum);
  assert (Int.equal (SLoc.stop_pos_cnum loc) expected_lexbuf.stop.pos_cnum);
  assert (
    Bool.equal (SLoc.is_none loc) (SLexbuf.Loc.equal expected_lexbuf SLexbuf.Loc.none));
  let rebuilt = SLoc.of_lexbuf_loc expected_lexbuf in
  assert (SLoc.equal loc rebuilt);
  assert (Stdune.Ordering.is_eq (SLoc.compare loc rebuilt));
  assert (Int.equal (SLoc.hash loc) (SLoc.hash rebuilt))
;;

let%quick_test
    ("Loc operations preserve canonical representation" [@config quick_test_config])
  =
  fun (loc_case : Loc_case.t) (extra_pos : Pos_case.t) ->
  let raw = Loc_case.to_lexbuf_loc loc_case in
  let loc = SLoc.create ~start:raw.start ~stop:raw.stop in
  assert_loc_canonical loc raw;
  (* set_start_to_stop *)
  assert_loc_canonical (SLoc.set_start_to_stop loc) { start = raw.stop; stop = raw.stop };
  (* set_start / set_stop *)
  let p = Pos_case.to_lexing extra_pos in
  assert_loc_canonical (SLoc.set_start loc p) { raw with start = p };
  assert_loc_canonical (SLoc.set_stop loc p) { raw with stop = p };
  (* of_pos *)
  assert_loc_canonical
    (SLoc.of_pos (p.pos_fname, p.pos_lnum, p.pos_cnum, p.pos_bol))
    { start = { p with pos_bol = 0; pos_cnum = p.pos_cnum }
    ; stop = { p with pos_bol = 0; pos_cnum = p.pos_bol }
    };
  (* drop_position *)
  let dropped_pos = SLexbuf.Position.in_file ~fname:raw.start.pos_fname in
  assert_loc_canonical
    (SLoc.drop_position loc)
    { start = dropped_pos; stop = dropped_pos };
  (* map_pos upward and downward across representation boundaries *)
  let shift_up (pos : Lexing.position) = { pos with pos_cnum = pos.pos_cnum + 1 } in
  assert_loc_canonical
    (SLoc.map_pos loc ~f:shift_up)
    { start = shift_up raw.start; stop = shift_up raw.stop };
  let collapse_to_in_file (pos : Lexing.position) =
    { pos with pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  assert_loc_canonical
    (SLoc.map_pos loc ~f:collapse_to_in_file)
    { start = collapse_to_in_file raw.start; stop = collapse_to_in_file raw.stop }
;;

let%quick_test ("Loc.compare, equal, and hash axioms" [@config quick_test_config]) =
  fun (a_case : Loc_case.t) (b_case : Loc_case.t) (c_case : Loc_case.t) ->
  let raw_a = Loc_case.to_lexbuf_loc a_case in
  let raw_b = Loc_case.to_lexbuf_loc b_case in
  let raw_c = Loc_case.to_lexbuf_loc c_case in
  let a = SLoc.of_lexbuf_loc raw_a in
  let b = SLoc.of_lexbuf_loc raw_b in
  let c = SLoc.of_lexbuf_loc raw_c in
  let eq_ab = SLoc.equal a b in
  assert (Bool.equal eq_ab (SLexbuf.Loc.equal raw_a raw_b));
  assert (Bool.equal eq_ab (Stdune.Ordering.is_eq (SLoc.compare a b)));
  if eq_ab then assert (Int.equal (SLoc.hash a) (SLoc.hash b));
  assert (Stdune.Ordering.is_eq (SLoc.compare a a));
  let cmp_ab = SLoc.compare a b in
  assert (Stdune.Ordering.equal cmp_ab (Stdune.Ordering.reverse SLoc.compare b a));
  let cmp_bc = SLoc.compare b c in
  let cmp_ac = SLoc.compare a c in
  match cmp_ab, cmp_bc with
  | (Lt | Eq), (Lt | Eq) ->
    assert (
      match cmp_ab, cmp_bc, cmp_ac with
      | Eq, Eq, Eq -> true
      | _, _, Lt -> true
      | _ -> false)
  | _ -> ()
;;
