open Stdune

let () = Dune_tests_common.init ()

let parse_pair s =
  let ast = Dune_lang.Parser.parse_string ~fname:"" ~mode:Single s in
  let env = Dune_lang.Pform.Env.initial ~stanza:(3, 0) ~extensions:[] in
  let osl = Dune_sexp.Decoder.enter Dune_lang.Ordered_set_lang.Unexpanded.decode in
  let decoder =
    Dune_lang.String_with_vars.set_decoding_env env (Dune_sexp.Decoder.pair osl osl)
  in
  Dune_sexp.Decoder.parse decoder Univ_map.empty ast
;;

let%expect_test "Ordered_set_lang.Unexpanded.equal handles :include" =
  let elem1, elem2 = parse_pair "((-foo) (-foo))" in
  let inc1, inc2 = parse_pair "(((:include foo.sexp)) ((:include foo.sexp)))" in
  let inc3, inc4 = parse_pair "(((:include foo.sexp)) ((:include bar.sexp)))" in
  Printf.printf
    "same element equal: %b\n"
    (Dune_lang.Ordered_set_lang.Unexpanded.equal elem1 elem2);
  Printf.printf
    "same include equal: %b\n"
    (Dune_lang.Ordered_set_lang.Unexpanded.equal inc1 inc2);
  Printf.printf
    "different include equal: %b\n"
    (Dune_lang.Ordered_set_lang.Unexpanded.equal inc3 inc4);
  [%expect
    {|
    same element equal: true
    same include equal: false
    different include equal: false
    |}]
;;
