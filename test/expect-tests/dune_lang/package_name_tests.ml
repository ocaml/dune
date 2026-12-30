open Stdune
module Package_name = Dune_lang.Package_name
module Lib_name = Dune_lang.Lib_name

let%expect_test "Package_name.of_string_opt" =
  let cases =
    [ "foo"
    ; "foo-bar"
    ; "foo_bar"
    ; "foo+bar"
    ; "FOO"
    ; "0a"
    ; "a0"
    ; ""
    ; " "
    ; "123"
    ; "---"
    ; "foo.bar"
    ; "foo&bar"
    ; "lib_that_doesn't_exist"
    ; "."
    ; ".."
    ; "../foo"
    ; "/foo"
    ]
  in
  List.iter cases ~f:(fun s ->
    Printf.printf "%S: %b\n" s (Option.is_some (Package_name.of_string_opt s)));
  [%expect
    {|
    "foo": true
    "foo-bar": true
    "foo_bar": true
    "foo+bar": true
    "FOO": true
    "0a": true
    "a0": true
    "": false
    " ": true
    "123": true
    "---": true
    "foo.bar": true
    "foo&bar": true
    "lib_that_doesn't_exist": true
    ".": true
    "..": true
    "../foo": true
    "/foo": true
    |}]
;;

let%expect_test "Lib_name.of_string_opt" =
  let cases =
    [ "foo"
    ; "foo.bar"
    ; "foo.123"
    ; "c-plugins-b.b"
    ; ""
    ; ".bar"
    ; "123"
    ; "123.bar"
    ; "foo&bar"
    ; "foo&bar.baz"
    ; "lib_that_doesn't_exist"
    ]
  in
  List.iter cases ~f:(fun s ->
    Printf.printf "%S: %b\n" s (Option.is_some (Lib_name.of_string_opt s)));
  [%expect
    {|
    "foo": true
    "foo.bar": true
    "foo.123": true
    "c-plugins-b.b": true
    "": false
    ".bar": false
    "123": true
    "123.bar": true
    "foo&bar": true
    "foo&bar.baz": true
    "lib_that_doesn't_exist": true
    |}]
;;
