open Stdune
open Dyn
open Dune_tests_common

let intersperse t ~sep = List.intersperse t ~sep |> list string |> print_dyn

let%expect_test _ =
  intersperse [] ~sep:"sep";
  [%expect {| [] |}]
;;

let%expect_test _ =
  intersperse [ "foo" ] ~sep:"sep";
  [%expect {| [ "foo" ] |}]
;;

let%expect_test _ =
  intersperse [ "foo"; "bar"; "baz" ] ~sep:"sep";
  [%expect {| [ "foo"; "sep"; "bar"; "sep"; "baz" ] |}]
;;

let%expect_test "List.hash distinguishes length and identity" =
  (* Bool.hash false = 0, so under any rolling hash that starts at 0,
     [], [false], [false; false], ... would all collide. The current
     implementation starts at 1, breaking that family of collisions. *)
  let h = List.hash Bool.hash in
  let print xs = Printf.printf "%d\n" (h xs) in
  print [];
  print [ false ];
  print [ false; false ];
  print [ false; false; false ];
  print [ true ];
  print [ true; false ];
  print [ false; true ];
  [%expect
    {|
    1
    31
    961
    29791
    32
    992
    962
    |}]
;;

let%expect_test "List.for_all2 reports length mismatch even after false element" =
  let show = function
    | Ok b -> Printf.printf "Ok %b\n" b
    | Error `Length_mismatch -> print_endline "Error Length_mismatch"
  in
  show (List.for_all2 [ 1; 2 ] [ 0 ] ~f:Int.equal);
  show (List.for_all2 [ 1; 2 ] [ 1 ] ~f:Int.equal);
  show (List.for_all2 [ 1 ] [ 0; 2 ] ~f:Int.equal);
  [%expect
    {|
    Error Length_mismatch
    Error Length_mismatch
    Error Length_mismatch
    |}]
;;
