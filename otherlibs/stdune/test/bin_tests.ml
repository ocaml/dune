open Stdune

let%expect_test "strip_exe" =
  List.iter [ "foo.exe"; "foo"; ".exe" ] ~f:(fun prog ->
    Printf.printf "%S -> %S\n" prog (Bin.strip_exe prog));
  (* A binary named just ".exe" is left with an empty name. *)
  [%expect
    {|
    "foo.exe" -> "foo"
    "foo" -> "foo"
    ".exe" -> ""
    |}]
;;
