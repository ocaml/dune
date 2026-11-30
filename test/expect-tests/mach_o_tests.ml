open Stdune
open Dune_rules

let () = Dune_tests_common.init ()

let test name contents =
  let path = Temp.create File ~prefix:"mach-o" ~suffix:"test" in
  Exn.protect
    ~finally:(fun () -> Temp.destroy File path)
    ~f:(fun () ->
      Io.with_file_out ~binary:true path ~f:(fun oc -> output_string oc contents);
      Printf.printf "%s: %b\n" name (Mach_o.has_magic path))
;;

let%expect_test "thin and universal magic values" =
  test "thin 32-bit big" "\xfe\xed\xfa\xce";
  test "thin 32-bit little" "\xce\xfa\xed\xfe";
  test "thin 64-bit big" "\xfe\xed\xfa\xcf";
  test "thin 64-bit little" "\xcf\xfa\xed\xfe";
  test "fat 32-bit big" "\xca\xfe\xba\xbe";
  test "fat 32-bit little" "\xbe\xba\xfe\xca";
  test "fat 64-bit big" "\xca\xfe\xba\xbf";
  test "fat 64-bit little" "\xbf\xba\xfe\xca";
  [%expect
    {|
    thin 32-bit big: true
    thin 32-bit little: true
    thin 64-bit big: true
    thin 64-bit little: true
    fat 32-bit big: true
    fat 32-bit little: true
    fat 64-bit big: true
    fat 64-bit little: true |}]
;;

let%expect_test "ordinary files and short input" =
  test "empty" "";
  test "short" "\xcf\xfa\xed";
  test "script" "#!/bin/sh\necho hello\n";
  test "bytecode" "#!/usr/bin/ocamlrun\nCaml1999X030";
  [%expect
    {|
    empty: false
    short: false
    script: false
    bytecode: false |}]
;;

let%expect_test "read errors propagate" =
  let path = Temp.create File ~prefix:"mach-o" ~suffix:"missing" in
  Temp.destroy File path;
  (match Mach_o.has_magic path with
   | result -> print_endline (string_of_bool result)
   | exception Sys_error _ -> print_endline "read error");
  [%expect {| read error |}]
;;
