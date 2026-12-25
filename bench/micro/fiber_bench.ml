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
