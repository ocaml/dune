open Stdune
open Fiber.O
module Scheduler = Common.Scheduler

let map_reduce_variants () =
  [ ( "seq"
    , fun input ~f ~empty ~combine ->
        Fiber.map_reduce_seq (List.to_seq input) ~f ~empty ~combine )
  ; ( "array"
    , fun input ~f ~empty ~combine ->
        Fiber.map_reduce_array (Array.of_list input) ~f ~empty ~combine )
  ; ("list", fun input ~f ~empty ~combine -> Fiber.map_reduce input ~f ~empty ~combine)
  ]
;;

let failure_messages errors =
  List.map errors ~f:(fun { Exn_with_backtrace.exn; _ } ->
    match exn with
    | Failure message -> message
    | exn -> Printexc.to_string exn)
  |> List.sort ~compare:String.compare
  |> String.concat ~sep:","
;;

let%expect_test "map_reduce" =
  let test =
    Fiber.sequential_iter (map_reduce_variants ()) ~f:(fun (name, map_reduce) ->
      printfn "%s:" name;
      let+ res =
        map_reduce
          [ 1; 2; 3 ]
          ~f:(fun x ->
            printfn "x: %d" x;
            Fiber.return x)
          ~empty:0
          ~combine:( + )
      in
      printfn "final: %d" res)
  in
  Scheduler.run test;
  [%expect
    {|
    seq:
    x: 1
    x: 2
    x: 3
    final: 6
    array:
    x: 1
    x: 2
    x: 3
    final: 6
    list:
    x: 1
    x: 2
    x: 3
    final: 6 |}]
;;

let%expect_test "map_reduce waits for all fibers" =
  let test =
    Fiber.sequential_iter (map_reduce_variants ()) ~f:(fun (name, map_reduce) ->
      printfn "%s:" name;
      let ivars = List.init 3 ~f:(fun _ -> Fiber.Ivar.create ()) in
      Fiber.fork_and_join_unit
        (fun () ->
           let+ res =
             map_reduce
               ivars
               ~f:(fun ivar ->
                 let+ x = Fiber.Ivar.read ivar in
                 printfn "x: %d" x;
                 x)
               ~empty:0
               ~combine:( + )
           in
           printfn "final: %d" res)
        (fun () ->
           let i = ref 0 in
           Fiber.parallel_iter ivars ~f:(fun ivar ->
             incr i;
             printfn "filling ivar %d" !i;
             Fiber.Ivar.fill ivar !i)))
  in
  Scheduler.run test;
  [%expect
    {|
    seq:
    filling ivar 1
    filling ivar 2
    filling ivar 3
    x: 1
    x: 2
    x: 3
    final: 6
    array:
    filling ivar 1
    filling ivar 2
    filling ivar 3
    x: 1
    x: 2
    x: 3
    final: 6
    list:
    filling ivar 1
    filling ivar 2
    filling ivar 3
    x: 1
    x: 2
    x: 3
    final: 6 |}]
;;

let%expect_test "map_reduce may combine in completion order" =
  let test =
    Fiber.sequential_iter (map_reduce_variants ()) ~f:(fun (name, map_reduce) ->
      printfn "%s:" name;
      let iv1 = Fiber.Ivar.create () in
      let iv2 = Fiber.Ivar.create () in
      let iv3 = Fiber.Ivar.create () in
      Fiber.fork_and_join_unit
        (fun () ->
           let+ res =
             map_reduce
               [ 1, iv1; 2, iv2; 3, iv3 ]
               ~f:(fun (n, ivar) ->
                 let+ () = Fiber.Ivar.read ivar in
                 printfn "completed: %d" n;
                 [ n ])
               ~empty:[]
               ~combine:List.append
           in
           let res = List.map res ~f:string_of_int |> String.concat ~sep:"; " in
           printfn "result: [%s]" res)
        (fun () ->
           let* () = Fiber.Ivar.fill iv3 () in
           let* () = Fiber.Ivar.fill iv2 () in
           Fiber.Ivar.fill iv1 ()))
  in
  Scheduler.run test;
  [%expect
    {|
    seq:
    completed: 3
    completed: 2
    completed: 1
    result: [3; 2; 1]
    array:
    completed: 3
    completed: 2
    completed: 1
    result: [3; 2; 1]
    list:
    completed: 3
    completed: 2
    completed: 1
    result: [3; 2; 1] |}]
;;

let%expect_test "map_reduce collects worker and combiner exceptions" =
  let test =
    Fiber.sequential_iter (map_reduce_variants ()) ~f:(fun (name, map_reduce) ->
      let workers_run = ref 0 in
      let* worker_result =
        Fiber.collect_errors (fun () ->
          map_reduce
            [ 1; 2; 3 ]
            ~f:(fun x ->
              let* () = Scheduler.yield () in
              incr workers_run;
              if x mod 2 = 1
              then failwith (Printf.sprintf "worker %d" x)
              else Fiber.return x)
            ~empty:0
            ~combine:( + ))
      in
      (match worker_result with
       | Error errors ->
         printfn
           "%s worker errors: %s (ran=%d)"
           name
           (failure_messages errors)
           !workers_run
       | Ok _ -> printfn "%s worker errors: unexpected success" name);
      workers_run := 0;
      let+ combine_result =
        Fiber.collect_errors (fun () ->
          map_reduce
            [ 1; 2; 3 ]
            ~f:(fun x ->
              let+ () = Scheduler.yield () in
              incr workers_run;
              x)
            ~empty:0
            ~combine:(fun acc x -> if x = 2 then failwith "combine" else acc + x))
      in
      match combine_result with
      | Error errors ->
        printfn
          "%s combine errors: %s (ran=%d)"
          name
          (failure_messages errors)
          !workers_run
      | Ok _ -> printfn "%s combine errors: unexpected success" name)
  in
  Scheduler.run test;
  [%expect
    {|
    seq worker errors: worker 1,worker 3 (ran=3)
    seq combine errors: combine (ran=3)
    array worker errors: worker 1,worker 3 (ran=3)
    array combine errors: combine (ran=3)
    list worker errors: worker 1,worker 3 (ran=3)
    list combine errors: combine (ran=3) |}]
;;

let%expect_test "map_reduce empty, singleton, mixed Return_t, and sync errors" =
  let test =
    Fiber.sequential_iter (map_reduce_variants ()) ~f:(fun (name, map_reduce) ->
      let* r_empty = map_reduce [] ~f:Fiber.return ~empty:10 ~combine:( + ) in
      let* r_single_ret = map_reduce [ 7 ] ~f:Fiber.return ~empty:0 ~combine:( + ) in
      let* r_single_yield =
        map_reduce
          [ 7 ]
          ~f:(fun x ->
            let+ () = Scheduler.yield () in
            x * 2)
          ~empty:0
          ~combine:( + )
      in
      let* r_last_yield =
        map_reduce
          [ 1; 2; 3 ]
          ~f:(fun x ->
            if x = 3
            then
              let+ () = Scheduler.yield () in
              x
            else Fiber.return x)
          ~empty:0
          ~combine:( + )
      in
      let* r_mid_yield =
        map_reduce
          [ 1; 2; 3; 4 ]
          ~f:(fun x ->
            if x = 2
            then
              let+ () = Scheduler.yield () in
              x
            else Fiber.return x)
          ~empty:0
          ~combine:( + )
      in
      printfn
        "%s: empty=%d single_ret=%d single_yield=%d last_yield=%d mid_yield=%d"
        name
        r_empty
        r_single_ret
        r_single_yield
        r_last_yield
        r_mid_yield;
      let ran = ref 0 in
      let* sync_worker_err =
        Fiber.collect_errors (fun () ->
          map_reduce
            [ 1; 2; 3; 4 ]
            ~f:(fun x ->
              incr ran;
              match x with
              | 1 -> Fiber.return x
              | 2 -> failwith "sync-2"
              | 3 ->
                let* () = Scheduler.yield () in
                failwith "async-3"
              | _ -> Fiber.return x)
            ~empty:0
            ~combine:( + ))
      in
      (match sync_worker_err with
       | Error errors ->
         printfn "%s sync worker errors: %s (ran=%d)" name (failure_messages errors) !ran
       | Ok _ -> printfn "%s unexpected ok" name);
      ran := 0;
      let+ sync_combine_err =
        Fiber.collect_errors (fun () ->
          map_reduce
            [ 1; 2; 3 ]
            ~f:(fun x ->
              incr ran;
              Fiber.return x)
            ~empty:0
            ~combine:(fun acc x ->
              if x >= 2 then failwith (Printf.sprintf "sync-combine-%d" x) else acc + x))
      in
      match sync_combine_err with
      | Error errors ->
        printfn "%s sync combine errors: %s (ran=%d)" name (failure_messages errors) !ran
      | Ok _ -> printfn "%s unexpected ok" name)
  in
  Scheduler.run test;
  let seq_boom =
    let rec make i () =
      if i = 2 then failwith "seq-lookahead" else Seq.Cons (i, make (i + 1))
    in
    make 1
  in
  let finalized = ref false in
  let seq_boom_res =
    Scheduler.run
      (Fiber.collect_errors (fun () ->
         Fiber.map_reduce_seq seq_boom ~empty:0 ~combine:( + ) ~f:(fun x ->
           Fiber.finalize
             (fun () ->
                let* () = Scheduler.yield () in
                Fiber.return x)
             ~finally:(fun () ->
               finalized := true;
               Fiber.return ()))))
  in
  (match seq_boom_res with
   | Error errors ->
     printfn "seq lookahead (finalized=%b): %s" !finalized (failure_messages errors)
   | Ok _ -> printfn "seq lookahead: unexpected ok");
  [%expect
    {|
    seq: empty=10 single_ret=7 single_yield=14 last_yield=6 mid_yield=10
    seq sync worker errors: async-3,sync-2 (ran=4)
    seq sync combine errors: sync-combine-2,sync-combine-3 (ran=3)
    array: empty=10 single_ret=7 single_yield=14 last_yield=6 mid_yield=10
    array sync worker errors: async-3,sync-2 (ran=4)
    array sync combine errors: sync-combine-2,sync-combine-3 (ran=3)
    list: empty=10 single_ret=7 single_yield=14 last_yield=6 mid_yield=10
    list sync worker errors: async-3,sync-2 (ran=4)
    list sync combine errors: sync-combine-2,sync-combine-3 (ran=3)
    seq lookahead (finalized=true): seq-lookahead |}]
;;
