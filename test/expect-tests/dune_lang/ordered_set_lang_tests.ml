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
    same include equal: true
    different include equal: false
    |}]
;;

let%expect_test "Ordered_set_lang.Unexpanded.encode round-trip quoting" =
  let env = Dune_lang.Pform.Env.initial ~stanza:(3, 0) ~extensions:[] in
  let ctx = Univ_map.singleton Dune_lang.String_with_vars.decoding_env_key env in
  let decode s =
    let ast = Dune_lang.Parser.parse_string ~fname:"<test>" ~mode:Single s in
    Dune_sexp.Decoder.parse
      (Dune_sexp.Decoder.enter Dune_lang.Ordered_set_lang.Unexpanded.decode)
      ctx
      ast
  in
  let roundtrip label input =
    let u = decode input in
    let encoded =
      Dune_sexp.List (Dune_lang.Ordered_set_lang.Unexpanded.encode u)
      |> Dune_sexp.to_string
    in
    match decode encoded with
    | u' ->
      Printf.printf
        "%s: encoded=%s equal=%b has_standard=%b\n"
        label
        encoded
        (Dune_lang.Ordered_set_lang.Unexpanded.equal u u')
        (Dune_lang.Ordered_set_lang.Unexpanded.has_standard u')
    | exception User_error.E msg ->
      Printf.printf
        "%s: encoded=%s ERROR: %s\n"
        label
        encoded
        (Format.asprintf "%a" Pp.to_fmt (User_message.pp msg) |> String.trim)
  in
  roundtrip "nested-list" {|(("b"))|};
  roundtrip "nested-diff" {|(("a" \ b))|};
  roundtrip "lit-standard" {|(":standard")|};
  roundtrip "lit-backslash" {|("\\")|};
  roundtrip "lit-colon" {|(":foo")|};
  [%expect
    {|
    nested-list: encoded=((b)) ERROR: File "<test>", line 1, characters 2-3:
    Error: This atom must be quoted because it is the first element of a list and
    doesn't start with - or:
    nested-diff: encoded=(((a) \ (b))) ERROR: File "<test>", line 1, characters 3-4:
    Error: This atom must be quoted because it is the first element of a list and
    doesn't start with - or:
    lit-standard: encoded=(:standard) equal=false has_standard=true
    lit-backslash: encoded=(\) equal=false has_standard=false
    lit-colon: encoded=(:foo) ERROR: File "<test>", line 1, characters 1-5:
    Error: undefined symbol :foo
    |}]
;;
