open Stdune
open Fiber.O

let run_fiber fiber =
  let pending = Queue.create () in
  let yield () =
    let ivar = Fiber.Ivar.create () in
    Queue.push pending ivar;
    Fiber.Ivar.read ivar
  in
  let iter () =
    match Queue.pop pending with
    | None -> assert false
    | Some ivar -> [ Fiber.Fill (ivar, ()) ]
  in
  Fiber.run ~iter (fiber yield)
;;

let%bench_fun ("parallel_iter all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () -> run_fiber (fun _yield -> Fiber.parallel_iter xs ~f:(fun _ -> Fiber.return ()))
;;

let%bench_fun ("parallel_iter one suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  let mid = n / 2 in
  fun () ->
    run_fiber (fun yield ->
      Fiber.parallel_iter xs ~f:(fun i -> if i = mid then yield () else Fiber.return ()))
;;

let%bench_fun ("parallel_iter 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.parallel_iter xs ~f:(fun i ->
        if i mod 10 = 0 then yield () else Fiber.return ()))
;;

let%bench_fun ("parallel_iter_seq all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield ->
      Fiber.parallel_iter_seq (List.to_seq xs) ~f:(fun _ -> Fiber.return ()))
;;

let%bench_fun ("parallel_iter_seq one suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  let mid = n / 2 in
  fun () ->
    run_fiber (fun yield ->
      Fiber.parallel_iter_seq (List.to_seq xs) ~f:(fun i ->
        if i = mid then yield () else Fiber.return ()))
;;

let%bench_fun ("seq (>>>) return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun _yield ->
    let rec loop i =
      if i = 0 then Fiber.return () else Fiber.return () >>> loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("and* both return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun _yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* _a = Fiber.return 1
        and* _b = Fiber.return 2 in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("and* one return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* () = Fiber.return ()
        and* () = yield () in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("both return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun _yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* _ = Fiber.both (Fiber.return 1) (Fiber.return 2) in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("parallel_map all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () -> run_fiber (fun _yield -> Fiber.parallel_map xs ~f:Fiber.return)
;;

let%bench_fun ("parallel_map one suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  let mid = n / 2 in
  fun () ->
    run_fiber (fun yield ->
      Fiber.parallel_map xs ~f:(fun i ->
        if i = mid
        then
          let+ () = yield () in
          i
        else Fiber.return i))
;;

let%bench_fun ("parallel_map 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.parallel_map xs ~f:(fun i ->
        if i mod 10 = 0
        then
          let+ () = yield () in
          i
        else Fiber.return i))
;;

module Int_map_parallel = Fiber.Make_parallel_map (Int.Map)

let%bench_fun ("Make_parallel_map all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let m = Int.Map.of_list_exn (List.init n ~f:(fun i -> i, i)) in
  fun () ->
    run_fiber (fun _yield ->
      Int_map_parallel.parallel_map m ~f:(fun _ v -> Fiber.return v))
;;

let%bench_fun ("Make_parallel_map 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let m = Int.Map.of_list_exn (List.init n ~f:(fun i -> i, i)) in
  fun () ->
    run_fiber (fun yield ->
      Int_map_parallel.parallel_map m ~f:(fun i v ->
        if i mod 10 = 0
        then
          let+ () = yield () in
          v
        else Fiber.return v))
;;

let%bench_fun ("fork_and_join both return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun _yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* _ =
          Fiber.fork_and_join (fun () -> Fiber.return 1) (fun () -> Fiber.return 2)
        in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("fork_and_join left return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* _ = Fiber.fork_and_join (fun () -> Fiber.return 1) yield in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("fork_and_join_unit both return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun _yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* () =
          Fiber.fork_and_join_unit (fun () -> Fiber.return ()) (fun () -> Fiber.return ())
        in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("fork_and_join_unit left return" [@indexed n = [ 10; 100; 1_000 ]]) =
  fun () ->
  run_fiber (fun yield ->
    let rec loop i =
      if i = 0
      then Fiber.return ()
      else
        let* () = Fiber.fork_and_join_unit (fun () -> Fiber.return ()) yield in
        loop (i - 1)
    in
    loop n)
;;

let%bench_fun ("sequential_iter all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield -> Fiber.sequential_iter xs ~f:(fun _ -> Fiber.return ()))
;;

let%bench_fun ("sequential_iter 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.sequential_iter xs ~f:(fun i ->
        if i mod 10 = 0 then yield () else Fiber.return ()))
;;

let%bench_fun ("sequential_iter_seq all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield ->
      Fiber.sequential_iter_seq (List.to_seq xs) ~f:(fun _ -> Fiber.return ()))
;;

let%bench_fun ("sequential_map all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () -> run_fiber (fun _yield -> Fiber.sequential_map xs ~f:Fiber.return)
;;

let%bench_fun ("sequential_map 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.sequential_map xs ~f:(fun i ->
        if i mod 10 = 0
        then
          let+ () = yield () in
          i
        else Fiber.return i))
;;

let%bench_fun ("map_reduce all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield -> Fiber.map_reduce xs ~f:Fiber.return ~empty:0 ~combine:( + ))
;;

let%bench_fun ("map_reduce 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.map_reduce
        xs
        ~f:(fun i ->
          if i mod 10 = 0
          then
            let+ () = yield () in
            i
          else Fiber.return i)
        ~empty:0
        ~combine:( + ))
;;

let%bench_fun ("map_reduce_array all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = Array.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield ->
      Fiber.map_reduce_array xs ~f:Fiber.return ~empty:0 ~combine:( + ))
;;

let%bench_fun ("map_reduce_array 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = Array.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.map_reduce_array
        xs
        ~f:(fun i ->
          if i mod 10 = 0
          then
            let+ () = yield () in
            i
          else Fiber.return i)
        ~empty:0
        ~combine:( + ))
;;

let%bench_fun ("map_reduce_seq all return" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun _yield ->
      Fiber.map_reduce_seq (List.to_seq xs) ~f:Fiber.return ~empty:0 ~combine:( + ))
;;

let%bench_fun ("map_reduce_seq 10pct suspend" [@indexed n = [ 10; 100; 1_000 ]]) =
  let xs = List.init n ~f:Fun.id in
  fun () ->
    run_fiber (fun yield ->
      Fiber.map_reduce_seq
        (List.to_seq xs)
        ~f:(fun i ->
          if i mod 10 = 0
          then
            let+ () = yield () in
            i
          else Fiber.return i)
        ~empty:0
        ~combine:( + ))
;;
