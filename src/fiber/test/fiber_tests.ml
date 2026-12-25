open Stdune
open Fiber.O
open Dyn
open Common

let%expect_test "basics" =
  test unit (Fiber.return ());
  [%expect {| () |}];
  test
    unit
    (let* () = Fiber.return () in
     Fiber.return ());
  [%expect {| () |}];
  test
    unit
    (let* () = Scheduler.yield () in
     Fiber.return ());
  [%expect {| () |}]
;;

let%expect_test "fibers are reusable and thunks run during execution" =
  let runs = ref 0 in
  let fiber =
    Fiber.of_thunk (fun () ->
      incr runs;
      Fiber.return !runs)
  in
  printfn "before: %d" !runs;
  test int fiber;
  test int fiber;
  [%expect
    {|
    before: 0
    1
    2 |}]
;;

let%expect_test "of_thunk_apply fibers are lazy and reusable" =
  let runs = ref 0 in
  let fiber =
    Fiber.of_thunk_apply
      (fun x ->
         incr runs;
         Fiber.return (x + !runs))
      10
  in
  printfn "before: %d" !runs;
  test int fiber;
  test int fiber;
  [%expect
    {|
    before: 0
    11
    12 |}]
;;

let%expect_test "bind_apply threads its argument" =
  let fiber =
    Fiber.bind_apply
      (Fiber.return 10)
      (fun result argument ->
         printfn "callback %d %d" result argument;
         Fiber.return (result + argument))
      5
  in
  test int fiber;
  test int fiber;
  [%expect
    {|
    callback 10 5
    15
    callback 10 5
    15 |}]
;;

let%expect_test "map chains preserve callback order and exceptions" =
  let chain ~length ~raise_at =
    List.init length ~f:(fun i -> i + 1)
    |> List.fold_left ~init:(Fiber.return 0) ~f:(fun fiber i ->
      Fiber.map fiber ~f:(fun x ->
        printfn "map %d: %d" i x;
        if raise_at = Some i then failwith (Int.to_string i);
        x + 1))
  in
  List.iter [ 1; 2; 3; 4 ] ~f:(fun length ->
    printfn "length %d" length;
    test int (chain ~length ~raise_at:None));
  List.iter [ 1; 2; 3; 4 ] ~f:(fun raise_at ->
    printfn "raise at %d" raise_at;
    let result =
      Scheduler.run
        (Fiber.collect_errors (fun () -> chain ~length:4 ~raise_at:(Some raise_at)))
    in
    match result with
    | Error [ { exn = Failure message; _ } ] -> printfn "caught %s" message
    | Ok _ | Error _ -> print_endline "unexpected result");
  [%expect
    {|
    length 1
    map 1: 0
    1
    length 2
    map 1: 0
    map 2: 1
    2
    length 3
    map 1: 0
    map 2: 1
    map 3: 2
    3
    length 4
    map 1: 0
    map 2: 1
    map 3: 2
    map 4: 3
    4
    raise at 1
    map 1: 0
    caught 1
    raise at 2
    map 1: 0
    map 2: 1
    caught 2
    raise at 3
    map 1: 0
    map 2: 1
    map 3: 2
    caught 3
    raise at 4
    map 1: 0
    map 2: 1
    map 3: 2
    map 4: 3
    caught 4 |}]
;;

let%expect_test "collect_errors" =
  test (backtrace_result unit) (Fiber.collect_errors (fun () -> raise Exit));
  [%expect {| Error [ { exn = "Stdlib.Exit"; backtrace = "" } ] |}]
;;

let[@inline never] raise_for_backtrace_test _ = raise Exit

let%expect_test "scheduler exceptions preserve user backtraces" =
  let previously_recording = Printexc.backtrace_status () in
  let result =
    Exn.protect
      ~f:(fun () ->
        Printexc.record_backtrace true;
        Scheduler.run
          (Fiber.collect_errors (fun () ->
             Fiber.map (Fiber.return ()) ~f:raise_for_backtrace_test)))
      ~finally:(fun () -> Printexc.record_backtrace previously_recording)
  in
  let backtrace =
    match result with
    | Error [ { exn = Exit; backtrace } ] -> backtrace
    | result ->
      Code_error.raise
        "Unexpected result in Fiber backtrace test"
        [ "result", backtrace_result unit result ]
  in
  let contains_test_frame =
    match Printexc.backtrace_slots backtrace with
    | None -> false
    | Some slots ->
      Array.exists slots ~f:(fun slot ->
        match Printexc.Slot.location slot with
        | None -> false
        | Some { filename; _ } -> Filename.basename filename = "fiber_tests.ml")
  in
  printfn "nonempty: %b" (Printexc.raw_backtrace_length backtrace > 0);
  printfn "contains user frame: %b" contains_test_frame;
  [%expect
    {|
    nonempty: true
    contains user frame: true |}]
;;

let%expect_test "reraise_all" =
  let exns =
    let exn = Exn_with_backtrace.capture Exit in
    [ exn; exn; exn ]
  in
  let fail () = Fiber.reraise_all exns in
  test (backtrace_result unit) (Fiber.collect_errors fail);
  [%expect
    {|
    Error
      [ { exn = "Stdlib.Exit"; backtrace = "" }
      ; { exn = "Stdlib.Exit"; backtrace = "" }
      ; { exn = "Stdlib.Exit"; backtrace = "" }
      ] |}];
  test
    (backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       Fiber.finalize_now fail ~finally:(fun () -> print_endline "finally")));
  [%expect
    {|
    finally
    Error
      [ { exn = "Stdlib.Exit"; backtrace = "" }
      ; { exn = "Stdlib.Exit"; backtrace = "" }
      ; { exn = "Stdlib.Exit"; backtrace = "" }
      ] |}];
  test
    unit
    ~expect_never:true
    (let+ _ = Fiber.reraise_all [] in
     print_endline "finish");
  [%expect
    {|
    [PASS] Never raised as expected |}]
;;

let%expect_test "collect_errors catches one error" =
  test (backtrace_result unit) (Fiber.collect_errors failing_fiber);
  [%expect
    {|
Error [ { exn = "Stdlib.Exit"; backtrace = "" } ]
|}]
;;

let%expect_test "collect_errors doesn't terminate on [never]" =
  test ~expect_never:true opaque (Fiber.collect_errors never_fiber);
  [%expect
    {|
[PASS] Never raised as expected
|}]
;;

let%expect_test "failing_fiber doesn't terminate" =
  test
    (backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       let* () = failing_fiber () in
       failing_fiber ()));
  [%expect
    {|
Error [ { exn = "Stdlib.Exit"; backtrace = "" } ]
|}]
;;

let%expect_test "collect_errors fail one concurrent child fibers raises" =
  test
    (backtrace_result (pair unit unit))
    (Fiber.collect_errors (fun () -> Fiber.fork_and_join failing_fiber long_running_fiber));
  [%expect
    {|
Error [ { exn = "Stdlib.Exit"; backtrace = "" } ]
|}]
;;

let%expect_test "collect_errors can run concurrently" =
  test
    (pair (backtrace_result unit) unit)
    (Fiber.fork_and_join
       (fun () -> Fiber.collect_errors failing_fiber)
       long_running_fiber);
  [%expect
    {|
(Error [ { exn = "Stdlib.Exit"; backtrace = "" } ], ())
|}]
;;

let map_reduce_errors_unit ~on_error t =
  Fiber.map_reduce_errors (module Monoid.Unit) ~on_error t
;;

let%expect_test "collect errors inside with_error_handler" =
  test
    (unit_result (backtrace_result unit))
    ~expect_never:false
    (map_reduce_errors_unit
       ~on_error:(fun _ ->
         print_endline "captured the error";
         Fiber.return ())
       (fun () ->
          let* res = Fiber.collect_errors (fun () -> raise (Failure "")) in
          match res with
          | Ok () -> assert false
          | Error l ->
            printfn "got %d errors out of collect_errors" (List.length l);
            let* () = Fiber.reraise_all l in
            assert false));
  [%expect
    {|
    got 1 errors out of collect_errors
    captured the error
    Error () |}]
;;

let%expect_test "collect_errors restores the execution context properly" =
  let var = Fiber.Var.create None in
  test
    unit
    (Fiber.Var.set var (Some "a") (fun () ->
       let* _res =
         Fiber.Var.set var (Some "b") (fun () ->
           Fiber.collect_errors (fun () ->
             Fiber.Var.set var (Some "c") (fun () -> raise Exit)))
       in
       let* v = Fiber.Var.get_exn var in
       print_endline v;
       Fiber.return ()));
  [%expect
    {|
    a
    () |}]
;;

let%expect_test "handlers bubble up errors to parent handlers" =
  test
    ~expect_never:false
    (unit_result unit)
    (Fiber.fork_and_join_unit long_running_fiber (fun () ->
       let log_error by (e : Exn_with_backtrace.t) =
         Printf.printf "%s: raised %s\n" by (Printexc.to_string e.exn)
       in
       map_reduce_errors_unit
         ~on_error:(fun err ->
           log_error "outer" err;
           Fiber.return ())
         (fun () ->
            Fiber.fork_and_join_unit failing_fiber (fun () ->
              Fiber.with_error_handler
                ~on_error:(fun exn ->
                  log_error "inner" exn;
                  raise Exit)
                failing_fiber))));
  [%expect
    {|
    outer: raised Stdlib.Exit
    inner: raised Stdlib.Exit
    outer: raised Stdlib.Exit
    Error () |}]
;;

let%expect_test "nested with_error_handler" =
  let fiber =
    Fiber.with_error_handler
      ~on_error:(fun exn ->
        print_endline "outer handler";
        Exn_with_backtrace.reraise exn)
      (fun () ->
         Fiber.with_error_handler
           ~on_error:(fun exn ->
             print_endline "inner handler";
             Exn_with_backtrace.reraise exn)
           (fun () -> raise Exit))
  in
  (try test unit fiber with
   | Exit -> print_endline "[PASS] got Exit");
  [%expect
    {|
     inner handler
     outer handler
     [PASS] got Exit |}]
;;

let must_set_flag f =
  let flag = ref false in
  let setter () = flag := true in
  let check_set () =
    print_endline (if !flag then "[PASS] flag set" else "[FAIL] flag not set")
  in
  try
    f setter;
    check_set ()
  with
  | e ->
    check_set ();
    raise e
;;

let%expect_test "finalize" =
  let fiber =
    Fiber.finalize
      ~finally:(fun () -> Fiber.return (print_endline "finally"))
      (fun () -> Fiber.return ())
  in
  test unit fiber;
  [%expect
    {|
    finally
    ()
  |}];
  let fiber =
    Fiber.finalize
      ~finally:(fun () -> Fiber.return (print_endline "finally"))
      (fun () -> raise Exit)
  in
  (try test unit fiber with
   | Exit -> print_endline "[PASS] got Exit");
  [%expect
    {|
    finally
    [PASS] got Exit |}]
;;

let%expect_test "finalize combines body and finalizer errors" =
  let run ~body_fails ~finalizer_fails =
    printfn "body=%b finalizer=%b" body_fails finalizer_fails;
    test
      (backtrace_result int)
      (Fiber.collect_errors (fun () ->
         Fiber.finalize
           (fun () ->
              let* () = Scheduler.yield () in
              if body_fails then failwith "body" else Fiber.return 42)
           ~finally:(fun () ->
             let* () = Scheduler.yield () in
             if finalizer_fails then failwith "finalizer" else Fiber.return ())))
  in
  run ~body_fails:false ~finalizer_fails:false;
  run ~body_fails:true ~finalizer_fails:false;
  run ~body_fails:false ~finalizer_fails:true;
  run ~body_fails:true ~finalizer_fails:true;
  [%expect
    {|
    body=false finalizer=false
    Ok 42
    body=true finalizer=false
    Error [ { exn = "Failure(\"body\")"; backtrace = "" } ]
    body=false finalizer=true
    Error [ { exn = "Failure(\"finalizer\")"; backtrace = "" } ]
    body=true finalizer=true
    Error
      [ { exn = "Failure(\"body\")"; backtrace = "" }
      ; { exn = "Failure(\"finalizer\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "finalize does not run the finalizer while the body is stalled" =
  test
    ~expect_never:true
    unit
    (Fiber.finalize never_fiber ~finally:(fun () ->
       print_endline "unexpected finalizer";
       Fiber.return ()));
  [%expect {| [PASS] Never raised as expected |}]
;;

let%expect_test "finalize_now is lazy and reusable" =
  let runs = ref 0 in
  let fiber =
    Fiber.finalize_now
      (fun () ->
         incr runs;
         printfn "body: %d" !runs;
         Fiber.return !runs)
      ~finally:(fun () -> printfn "finally: %d" !runs)
  in
  printfn "before: %d" !runs;
  test int fiber;
  test int fiber;
  [%expect
    {|
    before: 0
    body: 1
    finally: 1
    1
    body: 2
    finally: 2
    2 |}]
;;

let%expect_test "finalize_now combines body and finalizer errors" =
  List.iter [ false; true ] ~f:(fun yield ->
    printfn "yield=%b" yield;
    List.iter [ false; true ] ~f:(fun body_fails ->
      List.iter [ false; true ] ~f:(fun finalizer_fails ->
        test
          (backtrace_result int)
          (Fiber.collect_errors (fun () ->
             Fiber.finalize_now
               (fun () ->
                  if (not yield) && body_fails then failwith "body";
                  let* () = if yield then Scheduler.yield () else Fiber.return () in
                  if body_fails then failwith "body" else Fiber.return 42)
               ~finally:(fun () -> if finalizer_fails then failwith "finalizer"))))));
  [%expect
    {|
    yield=false
    Ok 42
    Error [ { exn = "Failure(\"finalizer\")"; backtrace = "" } ]
    Error [ { exn = "Failure(\"body\")"; backtrace = "" } ]
    Error
      [ { exn = "Failure(\"body\")"; backtrace = "" }
      ; { exn = "Failure(\"finalizer\")"; backtrace = "" }
      ]
    yield=true
    Ok 42
    Error [ { exn = "Failure(\"finalizer\")"; backtrace = "" } ]
    Error [ { exn = "Failure(\"body\")"; backtrace = "" } ]
    Error
      [ { exn = "Failure(\"body\")"; backtrace = "" }
      ; { exn = "Failure(\"finalizer\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "finalize_now waits for concurrent children and nests" =
  test
    (backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       Fiber.fork_and_join_unit
         (fun () ->
            Fiber.finalize_now
              (fun () ->
                 Fiber.finalize_now
                   (fun () ->
                      Fiber.fork_and_join_unit
                        (fun () -> failwith "body")
                        (fun () ->
                           let+ () = Scheduler.yield () in
                           print_endline "child finished"))
                   ~finally:(fun () -> failwith "inner"))
              ~finally:(fun () -> failwith "outer"))
         (fun () -> Fiber.return ())));
  [%expect
    {|
    child finished
    Error
      [ { exn = "Failure(\"body\")"; backtrace = "" }
      ; { exn = "Failure(\"inner\")"; backtrace = "" }
      ; { exn = "Failure(\"outer\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "finalize_now does not finalize a stalled body" =
  List.iter [ false; true ] ~f:(fun fail ->
    test
      ~expect_never:true
      (backtrace_result unit)
      (Fiber.collect_errors (fun () ->
         Fiber.finalize_now
           (fun () ->
              Fiber.fork_and_join_unit never_fiber (fun () ->
                if fail then raise Exit else Fiber.return ()))
           ~finally:(fun () -> print_endline "unexpected finalizer"))));
  [%expect
    {|
    [PASS] Never raised as expected
    [PASS] Never raised as expected |}]
;;

let%expect_test "finalize_now restores the error handler and variable scope" =
  let var = Fiber.Var.create "default" in
  test
    (backtrace_result unit)
    (Fiber.Var.set var "outer" (fun () ->
       Fiber.collect_errors (fun () ->
         Fiber.with_error_handler
           (fun () ->
              Fiber.finalize_now
                (fun () -> Fiber.Var.set var "inner" (fun () -> raise Exit))
                ~finally:(fun () -> failwith "finalizer"))
           ~on_error:(fun exn ->
             let* value = Fiber.Var.get var in
             print_endline value;
             Exn_with_backtrace.reraise exn))));
  [%expect
    {|
    outer
    outer
    Error
      [ { exn = "Stdlib.Exit"; backtrace = "" }
      ; { exn = "Failure(\"finalizer\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "finalize_now does not catch continuation errors" =
  test
    (backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       let* () =
         Fiber.finalize_now
           (fun () -> Fiber.return ())
           ~finally:(fun () -> print_endline "finally")
       in
       failwith "continuation"));
  [%expect
    {|
    finally
    Error [ { exn = "Failure(\"continuation\")"; backtrace = "" } ] |}]
;;

let%expect_test "nested finalize" =
  let fiber =
    Fiber.finalize
      ~finally:(fun () -> Fiber.return (print_endline "outer finally"))
      (fun () ->
         Fiber.finalize
           ~finally:(fun () -> Fiber.return (print_endline "inner finally"))
           (fun () -> raise Exit))
  in
  (try test unit fiber with
   | Exit -> print_endline "[PASS] got Exit");
  [%expect
    {|
    inner finally
    outer finally
    [PASS] got Exit |}]
;;

let%expect_test "context switch and raise inside finalize" =
  let fiber =
    let start_first = Fiber.Ivar.create () in
    let first_done = Fiber.Ivar.create () in
    Fiber.fork_and_join_unit
      (fun () ->
         let* () = Fiber.Ivar.read start_first in
         printf "Hello from first fiber!\n";
         Fiber.Ivar.fill first_done ())
      (fun () ->
         Fiber.finalize
           ~finally:(fun () -> Fiber.return (print_endline "finally"))
           (fun () ->
              let* () = Fiber.Ivar.fill start_first () in
              let* () = Fiber.Ivar.read first_done in
              printf "raising in second fiber\n";
              raise Exit))
  in
  (try test unit fiber with
   | Exit -> print_endline "[PASS] got Exit");
  [%expect
    {|
    Hello from first fiber!
    raising in second fiber
    finally
    [PASS] got Exit |}]
;;

let%expect_test "sequential_iter error handling" =
  let fiber =
    Fiber.finalize_now
      ~finally:(fun () -> print_endline "finally")
      (fun () ->
         map_reduce_errors_unit
           (fun () ->
              Fiber.sequential_iter [ 1; 2; 3 ] ~f:(fun x ->
                if x = 2 then raise Exit else Fiber.return (Printf.printf "count: %d\n" x)))
           ~on_error:(fun exn_with_bt ->
             printf "exn: %s\n%!" (Printexc.to_string exn_with_bt.exn);
             Fiber.return ()))
  in
  test (unit_result unit) fiber ~expect_never:false;
  [%expect
    {|
    count: 1
    exn: Stdlib.Exit
    finally
    Error () |}]
;;

let%expect_test "sequential_iter" =
  let fiber =
    Fiber.finalize_now
      ~finally:(fun () -> print_endline "finally")
      (fun () ->
         Fiber.sequential_iter [ 1; 2; 3 ] ~f:(fun x ->
           Fiber.return (Printf.printf "count: %d\n" x)))
  in
  test unit fiber;
  [%expect
    {|
    count: 1
    count: 2
    count: 3
    finally
    () |}]
;;

let%expect_test _ =
  must_set_flag (fun setter ->
    test ~expect_never:true unit
    @@ Fiber.fork_and_join_unit never_fiber (fun () ->
      let* res = Fiber.collect_errors failing_fiber in
      print_dyn (backtrace_result unit res);
      let* () = long_running_fiber () in
      Fiber.return (setter ())));
  [%expect
    {|
    Error [ { exn = "Stdlib.Exit"; backtrace = "" } ]
    [PASS] Never raised as expected
    [PASS] flag set |}]
;;

let%expect_test _ =
  let forking_fiber () =
    Fiber.parallel_map [ 1; 2; 3; 4; 5 ] ~f:(fun x ->
      let* () = Scheduler.yield () in
      if x mod 2 = 1 then Fiber.return () else Printf.ksprintf failwith "%d" x)
  in
  must_set_flag (fun setter ->
    test ~expect_never:true unit
    @@ Fiber.fork_and_join_unit never_fiber (fun () ->
      let* res = Fiber.collect_errors forking_fiber in
      print_dyn (backtrace_result (list unit) res);
      let* () = long_running_fiber () in
      Fiber.return (setter ())));
  [%expect
    {|
    Error
      [ { exn = "Failure(\"2\")"; backtrace = "" }
      ; { exn = "Failure(\"4\")"; backtrace = "" }
      ]
    [PASS] Never raised as expected
    [PASS] flag set |}]
;;

let sorted_failures v =
  Result.map_error
    v
    ~f:
      (List.sort ~compare:(fun (x : Exn_with_backtrace.t) (y : Exn_with_backtrace.t) ->
         match x.exn, y.exn with
         | Failure x, Failure y -> String.compare x y
         | _, _ -> assert false))
;;

let%expect_test "fork - exceptions always thrown" =
  test
    (fun x -> sorted_failures x |> backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       Fiber.fork_and_join_unit (fun () -> failwith "left") (fun () -> failwith "right")));
  [%expect
    {|
    Error
      [ { exn = "Failure(\"left\")"; backtrace = "" }
      ; { exn = "Failure(\"right\")"; backtrace = "" }
      ] |}]
;;

let test iter =
  test
    (fun x -> sorted_failures x |> backtrace_result unit)
    (Fiber.collect_errors (fun () ->
       iter [ 1; 2; 3 ] ~f:(fun x -> failwith (Int.to_string x))))
;;

let%expect_test "parallel_iter - all exceptions raised" =
  test Fiber.parallel_iter;
  [%expect
    {|
    Error
      [ { exn = "Failure(\"1\")"; backtrace = "" }
      ; { exn = "Failure(\"2\")"; backtrace = "" }
      ; { exn = "Failure(\"3\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "sequential_iter - stop after first exception" =
  test Fiber.sequential_iter;
  [%expect
    {|
    Error [ { exn = "Failure(\"1\")"; backtrace = "" } ] |}]
;;

let%expect_test "parallel_map preserves input order" =
  let iv1 = Fiber.Ivar.create () in
  let iv2 = Fiber.Ivar.create () in
  let iv3 = Fiber.Ivar.create () in
  let map () =
    let+ result =
      Fiber.parallel_map
        [ 1, iv1; 2, iv2; 3, iv3 ]
        ~f:(fun (i, ivar) ->
          let+ () = Fiber.Ivar.read ivar in
          i)
    in
    printfn "%s" (String.concat ~sep:"," (List.map result ~f:Int.to_string))
  in
  let fill () =
    let* () = Scheduler.yield () in
    let* () = Fiber.Ivar.fill iv3 () in
    let* () = Fiber.Ivar.fill iv1 () in
    Fiber.Ivar.fill iv2 ()
  in
  Scheduler.run (Fiber.fork_and_join_unit map fill);
  [%expect {| 1,2,3 |}]
;;

let%expect_test "all_concurrently_unit" =
  Scheduler.run
    (let+ () = Fiber.all_concurrently_unit [] in
     printf "empty list");
  [%expect {| empty list |}];
  Scheduler.run
    (let+ () = Fiber.all_concurrently_unit [ Fiber.return () ] in
     printf "singleton list");
  [%expect {| singleton list |}];
  Scheduler.run
    (let print i =
       Fiber.of_thunk (fun () ->
         printfn "print: %i" i;
         Fiber.return ())
     in
     let+ () = Fiber.all_concurrently_unit [ print 1; print 2 ] in
     printf "multi element list");
  [%expect
    {|
    print: 1
    print: 2
    multi element list |}];
  Scheduler.run
    (let print i =
       Fiber.of_thunk (fun () ->
         printfn "print: %i" i;
         Fiber.return ())
     in
     let fail = Fiber.of_thunk (fun () -> raise Exit) in
     let+ () =
       let+ res =
         Fiber.collect_errors (fun () -> Fiber.all_concurrently_unit [ print 1; fail ])
       in
       match res with
       | Error [ { exn = Exit; _ } ] -> printfn "successfully caught error"
       | Ok () -> assert false
       | Error _ -> assert false
     in
     printf "multi element list");
  [%expect
    {|
    print: 1
    successfully caught error
    multi element list |}]
;;

let%expect_test "Return fast-path helpers and combinators" =
  let thunk_unit () = Fiber.of_thunk (fun () -> Fiber.return ()) in
  printfn "is_return (return 1) = %b" (Fiber.is_return (Fiber.return 1));
  printfn "is_return (thunk) = %b" (Fiber.is_return (thunk_unit ()));
  printfn
    "peek_return (return 42) = %s"
    (Dyn.to_string (Dyn.option Dyn.int (Fiber.peek_return (Fiber.return 42))));
  printfn
    "peek_return (thunk) = %s"
    (Dyn.to_string (Dyn.option Dyn.unit (Fiber.peek_return (thunk_unit ()))));
  printfn
    "is_return (ignore (return 1)) = %b"
    (Fiber.is_return (Fiber.ignore (Fiber.return 1)));
  printfn "is_return (ignore thunk) = %b" (Fiber.is_return (Fiber.ignore (thunk_unit ())));
  printfn
    "is_return (return () >>> return 1) = %b"
    (Fiber.is_return (Fiber.return () >>> Fiber.return 1));
  printfn
    "is_return (and* return return) = %b"
    (Fiber.is_return (Fiber.O.( and* ) (Fiber.return 1) (Fiber.return 2)));
  printfn
    "is_return (both return return) = %b"
    (Fiber.is_return (Fiber.both (Fiber.return 1) (Fiber.return 2)));
  let a, b =
    Scheduler.run
      (let+ a = Fiber.return 1
       and+ b = Fiber.of_thunk (fun () -> Fiber.return 2) in
       a, b)
  in
  printfn "and+ return/thunk = (%d, %d)" a b;
  let a, b =
    Scheduler.run
      (let+ a = Fiber.of_thunk (fun () -> Fiber.return 3)
       and+ b = Fiber.return 4 in
       a, b)
  in
  printfn "and+ thunk/return = (%d, %d)" a b;
  [%expect
    {|
    is_return (return 1) = true
    is_return (thunk) = false
    peek_return (return 42) = Some 42
    peek_return (thunk) = None
    is_return (ignore (return 1)) = true
    is_return (ignore thunk) = false
    is_return (return () >>> return 1) = true
    is_return (and* return return) = true
    is_return (both return return) = true
    and+ return/thunk = (1, 2)
    and+ thunk/return = (3, 4) |}]
;;

let%expect_test "parallel_iter and parallel_iter_seq with Return_t and errors" =
  let run_case name iter =
    let log = ref [] in
    Scheduler.run
      (iter [ 1; 2; 3; 4 ] ~f:(fun i ->
         if i mod 2 = 1
         then Fiber.return ()
         else
           let+ () = Scheduler.yield () in
           log := i :: !log));
    printfn
      "%s mixed: %s"
      name
      (List.rev !log |> List.map ~f:Int.to_string |> String.concat ~sep:",");
    let res =
      Scheduler.run
        (Fiber.collect_errors (fun () ->
           iter [ 1; 2; 3; 4 ] ~f:(fun i ->
             match i with
             | 1 -> Fiber.return ()
             | 2 -> failwith "sync-2"
             | 3 -> Fiber.return ()
             | _ -> failwith "sync-4")))
    in
    printfn
      "%s errors: %s"
      name
      (Dyn.to_string (backtrace_result unit (sorted_failures res)))
  in
  run_case "list" Fiber.parallel_iter;
  run_case "seq" (fun l ~f -> Fiber.parallel_iter_seq (List.to_seq l) ~f);
  [%expect
    {|
    list mixed: 2,4
    list errors: Error
      [ { exn = "Failure(\"sync-2\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-4\")"; backtrace = "" }
      ]
    seq mixed: 2,4
    seq errors: Error
      [ { exn = "Failure(\"sync-2\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-4\")"; backtrace = "" }
      ] |}]
;;

let%expect_test "parallel_map and Make_parallel_map Return_t fast paths and errors" =
  let module Int_map_parallel = Fiber.Make_parallel_map (Int.Map) in
  let show_list l = List.map l ~f:Int.to_string |> String.concat ~sep:"," in
  let run_cases name map =
    printfn "%s empty: %s" name (show_list (Scheduler.run (map [] ~f:Fiber.return)));
    printfn
      "%s single-ret: %s"
      name
      (show_list (Scheduler.run (map [ 7 ] ~f:Fiber.return)));
    printfn
      "%s single-yield: %s"
      name
      (show_list
         (Scheduler.run
            (map [ 7 ] ~f:(fun x ->
               let+ () = Scheduler.yield () in
               x * 2))));
    printfn
      "%s all-ret: %s"
      name
      (show_list (Scheduler.run (map [ 1; 2; 3; 4 ] ~f:(fun x -> Fiber.return (x * 10)))));
    printfn
      "%s last-yield: %s"
      name
      (show_list
         (Scheduler.run
            (map [ 1; 2; 3; 4 ] ~f:(fun x ->
               if x = 4
               then
                 let+ () = Scheduler.yield () in
                 x * 10
               else Fiber.return (x * 10)))));
    printfn
      "%s mid-yield: %s"
      name
      (show_list
         (Scheduler.run
            (map [ 1; 2; 3; 4; 5 ] ~f:(fun x ->
               if x = 3
               then
                 let+ () = Scheduler.yield () in
                 x * 10
               else Fiber.return (x * 10)))));
    printfn
      "%s first-yield: %s"
      name
      (show_list
         (Scheduler.run
            (map [ 1; 2; 3; 4 ] ~f:(fun x ->
               if x = 1
               then
                 let+ () = Scheduler.yield () in
                 x * 10
               else Fiber.return (x * 10)))));
    let ran = ref [] in
    let err_res =
      Scheduler.run
        (Fiber.collect_errors (fun () ->
           map [ 1; 2; 3; 4; 5 ] ~f:(fun x ->
             ran := x :: !ran;
             match x with
             | 1 -> Fiber.return x
             | 2 -> failwith "sync-2"
             | 3 ->
               let+ () = Scheduler.yield () in
               x
             | 4 ->
               let* () = Scheduler.yield () in
               failwith "async-4"
             | _ -> failwith "sync-5")))
    in
    printfn
      "%s errors (ran=%s): %s"
      name
      (show_list (List.rev !ran))
      (Dyn.to_string (backtrace_result (list int) (sorted_failures err_res)))
  in
  run_cases "list" Fiber.parallel_map;
  run_cases "map" (fun l ~f ->
    let m = Int.Map.of_list_exn (List.map l ~f:(fun x -> x, x)) in
    let+ m = Int_map_parallel.parallel_map m ~f:(fun _ v -> f v) in
    Int.Map.values m);
  [%expect
    {|
    list empty:
    list single-ret: 7
    list single-yield: 14
    list all-ret: 10,20,30,40
    list last-yield: 10,20,30,40
    list mid-yield: 10,20,30,40,50
    list first-yield: 10,20,30,40
    list errors (ran=1,2,3,4,5): Error
      [ { exn = "Failure(\"async-4\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-2\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-5\")"; backtrace = "" }
      ]
    map empty:
    map single-ret: 7
    map single-yield: 14
    map all-ret: 10,20,30,40
    map last-yield: 10,20,30,40
    map mid-yield: 10,20,30,40,50
    map first-yield: 10,20,30,40
    map errors (ran=1,2,3,4,5): Error
      [ { exn = "Failure(\"async-4\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-2\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-5\")"; backtrace = "" }
      ] |}]
;;

let%expect_test
    "parallel_iter and parallel_iter_seq trailing Return_t () and mixed errors"
  =
  let run_case name iter =
    let ran = ref [] in
    Scheduler.run
      (iter [ 1; 2; 3; 4; 5 ] ~f:(fun i ->
         ran := i :: !ran;
         if i = 1
         then
           let+ () = Scheduler.yield () in
           ran := -i :: !ran
         else Fiber.return ()));
    printfn
      "%s first-yield: %s"
      name
      (List.rev !ran |> List.map ~f:Int.to_string |> String.concat ~sep:",");
    let res =
      Scheduler.run
        (Fiber.collect_errors (fun () ->
           iter [ 1; 2; 3; 4; 5 ] ~f:(fun i ->
             match i with
             | 1 ->
               let* () = Scheduler.yield () in
               failwith "async-1"
             | 2 -> Fiber.return ()
             | 3 -> failwith "sync-3"
             | 4 -> Fiber.return ()
             | _ ->
               let* () = Scheduler.yield () in
               failwith "async-5")))
    in
    printfn
      "%s mixed-errors: %s"
      name
      (Dyn.to_string (backtrace_result unit (sorted_failures res)))
  in
  run_case "list" Fiber.parallel_iter;
  run_case "seq" (fun l ~f -> Fiber.parallel_iter_seq (List.to_seq l) ~f);
  let seq_boom_1 =
    let rec make i () =
      if i = 2 then failwith "seq-boom-1" else Seq.Cons (i, make (i + 1))
    in
    make 1
  in
  let res_boom_1 =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.parallel_iter_seq seq_boom_1 ~f:(fun _ ->
           let* () = Scheduler.yield () in
           failwith "elem-1-err")))
  in
  printfn
    "seq lookahead-1: %s"
    (Dyn.to_string (backtrace_result unit (sorted_failures res_boom_1)));
  let seq_boom_2 =
    let rec make i () =
      if i = 3 then failwith "seq-boom-2" else Seq.Cons (i, make (i + 1))
    in
    make 1
  in
  let called_2 = ref false in
  let res_boom_2 =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.parallel_iter_seq seq_boom_2 ~f:(fun i ->
           if i = 2 then called_2 := true;
           let* () = Scheduler.yield () in
           Fiber.return ())))
  in
  printfn
    "seq lookahead-2 (called_2=%b): %s"
    !called_2
    (Dyn.to_string (backtrace_result unit (sorted_failures res_boom_2)));
  [%expect
    {|
    list first-yield: 1,2,3,4,5,-1
    list mixed-errors: Error
      [ { exn = "Failure(\"async-1\")"; backtrace = "" }
      ; { exn = "Failure(\"async-5\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-3\")"; backtrace = "" }
      ]
    seq first-yield: 1,2,3,4,5,-1
    seq mixed-errors: Error
      [ { exn = "Failure(\"async-1\")"; backtrace = "" }
      ; { exn = "Failure(\"async-5\")"; backtrace = "" }
      ; { exn = "Failure(\"sync-3\")"; backtrace = "" }
      ]
    seq lookahead-1: Error
      [ { exn = "Failure(\"elem-1-err\")"; backtrace = "" }
      ; { exn = "Failure(\"seq-boom-1\")"; backtrace = "" }
      ]
    seq lookahead-2 (called_2=false): Error [ { exn = "Failure(\"seq-boom-2\")"; backtrace = "" } ]
    |}]
;;

let%expect_test "fork_and_join and fork_and_join_unit Return_t fast paths and errors" =
  let a, b =
    Scheduler.run
      (Fiber.fork_and_join (fun () -> Fiber.return 1) (fun () -> Fiber.return 2))
  in
  printfn "both-ret = (%d, %d)" a b;
  let a, b =
    Scheduler.run
      (Fiber.fork_and_join
         (fun () -> Fiber.return 1)
         (fun () ->
            let+ () = Scheduler.yield () in
            2))
  in
  printfn "left-ret = (%d, %d)" a b;
  let a, b =
    Scheduler.run
      (Fiber.fork_and_join
         (fun () ->
            let+ () = Scheduler.yield () in
            1)
         (fun () -> Fiber.return 2))
  in
  printfn "right-ret = (%d, %d)" a b;
  let u1 =
    Scheduler.run
      (Fiber.fork_and_join_unit (fun () -> Fiber.return ()) (fun () -> Fiber.return 42))
  in
  let u2 =
    Scheduler.run
      (Fiber.fork_and_join_unit
         (fun () -> Fiber.return ())
         (fun () ->
            let+ () = Scheduler.yield () in
            43))
  in
  printfn "unit = %d, %d" u1 u2;
  let err_left_sync_right_async =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.fork_and_join
           (fun () -> failwith "left-sync")
           (fun () ->
              let* () = Scheduler.yield () in
              failwith "right-async")))
  in
  printfn
    "left-sync/right-async = %s"
    (Dyn.to_string
       (backtrace_result (pair int int) (sorted_failures err_left_sync_right_async)));
  let err_left_ret_right_sync =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.fork_and_join (fun () -> Fiber.return 1) (fun () -> failwith "right-sync")))
  in
  printfn
    "left-ret/right-sync = %s"
    (Dyn.to_string (backtrace_result (pair int int) err_left_ret_right_sync));
  let err_unit_both =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.fork_and_join_unit
           (fun () -> failwith "u-left")
           (fun () ->
              let* () = Scheduler.yield () in
              failwith "u-right")))
  in
  printfn
    "unit both errors = %s"
    (Dyn.to_string (backtrace_result int (sorted_failures err_unit_both)));
  [%expect
    {|
    both-ret = (1, 2)
    left-ret = (1, 2)
    right-ret = (1, 2)
    unit = 42, 43
    left-sync/right-async = Error
      [ { exn = "Failure(\"left-sync\")"; backtrace = "" }
      ; { exn = "Failure(\"right-async\")"; backtrace = "" }
      ]
    left-ret/right-sync = Error [ { exn = "Failure(\"right-sync\")"; backtrace = "" } ]
    unit both errors = Error
      [ { exn = "Failure(\"u-left\")"; backtrace = "" }
      ; { exn = "Failure(\"u-right\")"; backtrace = "" }
      ] |}]
;;

let%expect_test
    "sequential_map, sequential_iter, sequential_iter_seq fast paths and errors"
  =
  let show_list l = List.map l ~f:Int.to_string |> String.concat ~sep:"," in
  printfn
    "is_return empty iter = %b"
    (Fiber.is_return (Fiber.sequential_iter [] ~f:Fiber.return));
  printfn
    "is_return empty map = %b"
    (Fiber.is_return (Fiber.sequential_map [] ~f:Fiber.return));
  printfn
    "map single-ret = %s"
    (show_list (Scheduler.run (Fiber.sequential_map [ 7 ] ~f:Fiber.return)));
  printfn
    "map mixed = %s"
    (show_list
       (Scheduler.run
          (Fiber.sequential_map [ 1; 2; 3; 4 ] ~f:(fun x ->
             if x mod 2 = 0
             then
               let+ () = Scheduler.yield () in
               x * 10
             else Fiber.return (x * 10)))));
  let ran = ref [] in
  let map_err =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.sequential_map [ 1; 2; 3 ] ~f:(fun x ->
           ran := x :: !ran;
           if x = 2 then failwith "stop" else Fiber.return x)))
  in
  printfn
    "map error (ran=%s): %s"
    (show_list (List.rev !ran))
    (Dyn.to_string (backtrace_result (list int) map_err));
  let seq_ran = ref [] in
  let failing_seq =
    let rec make i () =
      if i = 3 then failwith "seq-boom";
      Seq.Cons (i, make (i + 1))
    in
    make 1
  in
  let seq_err =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.sequential_iter_seq failing_seq ~f:(fun x ->
           seq_ran := x :: !seq_ran;
           if x = 2 then Scheduler.yield () else Fiber.return ())))
  in
  printfn
    "seq error (ran=%s): %s"
    (show_list (List.rev !seq_ran))
    (Dyn.to_string (backtrace_result unit seq_err));
  let rec deep_iter n =
    if n = 0
    then Fiber.return ()
    else
      Fiber.of_thunk (fun () ->
        Fiber.sequential_iter [ () ] ~f:(fun () -> deep_iter (n - 1)))
  in
  Scheduler.run (deep_iter 100_000);
  print_endline "deep_iter ok";
  [%expect
    {|
    is_return empty iter = true
    is_return empty map = true
    map single-ret = 7
    map mixed = 10,20,30,40
    map error (ran=1,2): Error [ { exn = "Failure(\"stop\")"; backtrace = "" } ]
    seq error (ran=1,2): Error [ { exn = "Failure(\"seq-boom\")"; backtrace = "" } ]
    deep_iter ok |}]
;;
