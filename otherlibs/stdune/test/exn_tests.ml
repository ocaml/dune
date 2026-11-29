open Stdune

let%expect_test "try_all runs all thunks and re-raises the first exception" =
  Exn.try_all [];
  Exn.try_all [ (fun () -> print_endline "a"); (fun () -> print_endline "b") ];
  (match
     Exn.try_all
       [ (fun () ->
           print_endline "step 1";
           failwith "first")
       ; (fun () ->
           print_endline "step 2";
           failwith "second")
       ; (fun () -> print_endline "step 3")
       ]
   with
   | () -> print_endline "unexpected success"
   | exception Failure msg -> printfn "caught: %s" msg);
  [%expect
    {|
    a
    b
    step 1
    step 2
    step 3
    caught: first
    |}]
;;
