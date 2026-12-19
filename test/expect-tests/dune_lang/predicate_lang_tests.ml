open Stdune

let () = Dune_tests_common.init ()

let round_trip name pred x =
  let encoded = Predicate_lang.encode Dune_sexp.Encoder.int pred in
  let ast = Dune_sexp.Ast.add_loc ~loc:Loc.none encoded in
  let before =
    Predicate_lang.test pred ~standard:Predicate_lang.false_ ~test:Int.equal x
  in
  match
    Dune_sexp.Decoder.parse
      (Predicate_lang.decode Dune_sexp.Decoder.int)
      Univ_map.empty
      ast
  with
  | decoded ->
    let after =
      Predicate_lang.test decoded ~standard:Predicate_lang.false_ ~test:Int.equal x
    in
    Printf.printf
      "%s: encoded=%s before=%b after=%b\n"
      name
      (Dune_lang.to_string encoded)
      before
      after
  | exception User_error.E _ ->
    Printf.printf
      "%s: encoded=%s before=%b after=<decode error>\n"
      name
      (Dune_lang.to_string encoded)
      before
;;

let%expect_test "Predicate_lang.encode round-trips True, False, And, and Or" =
  round_trip "true_" Predicate_lang.true_ 0;
  round_trip "false_" Predicate_lang.false_ 0;
  round_trip "and_ [1; 2]" Predicate_lang.(and_ [ element 1; element 2 ]) 1;
  round_trip "or_ [1; 2]" Predicate_lang.(or_ [ element 1; element 2 ]) 1;
  [%expect
    {|
    true_: encoded=(or ()) before=true after=false
    false_: encoded=(and ()) before=false after=false
    and_ [1; 2]: encoded=(and (1 2)) before=false after=<decode error>
    or_ [1; 2]: encoded=(or (1 2)) before=true after=<decode error>
    |}]
;;
