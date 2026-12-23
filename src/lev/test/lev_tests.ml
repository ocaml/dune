open Stdune
open Printf
open Lev
module List = ListLabels

let%expect_test "version" =
  let major, minor = ev_version () in
  printf "version (%d, %d)\n" major minor;
  [%expect {| version (4, 33) |}]
;;

let%expect_test "default" =
  ignore (Loop.default ());
  [%expect {||}]
;;

let span_of_secs = Time.Span.of_secs
let immediately = span_of_secs 0.00001

let%expect_test "now" =
  let loop = Loop.default () in
  let (_ : Time.t) = Loop.now loop in
  [%expect {||}]
;;

let%expect_test "sleep" =
  Lev.sleep (span_of_secs 0.1);
  [%expect {||}]
;;

let%expect_test "suspend/resume" =
  let loop = Loop.create () in
  Loop.suspend loop;
  Loop.resume loop;
  [%expect {||}]
;;

let%expect_test "create and run" =
  let ev = Loop.create () in
  (match Loop.run ev Nowait with
   | `No_more_active_watchers -> ()
   | `Otherwise -> assert false);
  [%expect {||}]
;;

let%expect_test "supported backends include the active backend" =
  let loop = Loop.create () in
  let backend = Loop.backend loop in
  printf "supported = %b\n" (Backend.Set.mem (Backend.supported ()) backend);
  [%expect {| supported = true |}]
;;

let%expect_test "timer" =
  let loop = Loop.create () in
  let timer =
    Timer.create ~after:(span_of_secs 0.001) (fun timer ->
      print_endline "fired timer";
      Timer.stop timer loop)
  in
  Timer.start timer loop;
  ignore (Lev.Loop.run loop Once);
  [%expect
    {|
    fired timer |}]
;;

let%expect_test "timer remaining is boxed correctly" =
  let loop = Loop.create () in
  let timer = Timer.create ~after:(span_of_secs 1.0) (fun _ -> ()) in
  Timer.start timer loop;
  let remaining = Time.Span.to_secs (Timer.remaining timer loop) in
  printf "remaining positive = %b\n" (remaining > 0.);
  Timer.stop timer loop;
  [%expect {| remaining positive = true |}]
;;

let%expect_test "timer - not repeats" =
  let loop = Loop.create () in
  let timer = Timer.create ~after:immediately (fun _ -> print_endline "fired timer") in
  Timer.start timer loop;
  ignore (Lev.Loop.run loop Once);
  ignore (Lev.Loop.run loop Once);
  Timer.stop timer loop;
  [%expect
    {|
    fired timer |}]
;;

let%expect_test "timer - cancellation with stop" =
  let loop = Loop.create () in
  let timer =
    Timer.create ~after:(span_of_secs 6.5) (fun _ -> print_endline "fired timer")
  in
  Timer.start timer loop;
  ignore (Lev.Loop.run loop Nowait);
  Timer.stop timer loop;
  ignore (Lev.Loop.run loop Once);
  [%expect {| |}]
;;

let%expect_test "periodic timer" =
  let loop = Loop.create () in
  let timer =
    let count = ref 3 in
    Timer.create ~after:Time.Span.zero ~repeat:(span_of_secs 0.02) (fun timer ->
      if !count = 0
      then (
        let () = print_endline "stopping timer" in
        Timer.stop timer loop)
      else (
        decr count;
        print_endline "fired timer"))
  in
  Timer.start timer loop;
  ignore (Lev.Loop.run_until_done loop);
  [%expect
    {|
    fired timer
    fired timer
    fired timer
    stopping timer |}]
;;

let%expect_test "cleanup callbacks" =
  let loop = Loop.create () in
  let cleanup = Cleanup.create (fun _ -> print_endline "cleanup") in
  Cleanup.start cleanup loop;
  ignore (Loop.run loop Nowait);
  Loop.destroy loop;
  [%expect {| cleanup |}]
;;

let%expect_test "periodic - regular" =
  let loop = Loop.create () in
  let periodic =
    Periodic.create
      (fun p ->
         print_endline "periodic fired";
         Periodic.stop p loop)
      (Regular { offset = Time.add (Loop.now loop) (span_of_secs 0.1); interval = None })
  in
  Periodic.start periodic loop;
  Loop.run_until_done loop;
  [%expect {| periodic fired |}]
;;

let%expect_test "periodic - custom" =
  let loop = Loop.create () in
  let periodic =
    Periodic.create
      (fun p ->
         print_endline "periodic fired";
         Periodic.stop p loop)
      (Custom (fun _ ~now -> Time.add now (span_of_secs 0.2)))
  in
  Periodic.start periodic loop;
  Loop.run_until_done loop;
  [%expect {| periodic fired |}]
;;

let%expect_test "check/idle/prepare" =
  let loop = Loop.create () in
  let check = Check.create (fun _ -> print_endline "check") in
  let idle = Idle.create (fun _ -> print_endline "idle") in
  let prepare = Prepare.create (fun _ -> print_endline "prepare") in
  [ Check.start check; Idle.start idle; Prepare.start prepare ]
  |> List.iter ~f:(fun f -> f loop);
  ignore (Loop.run loop Once);
  [%expect
    {|
    prepare
    check
    idle |}]
;;

let%expect_test "async" =
  let loop = Loop.create () in
  let async = Async.create (fun _ -> print_endline "async fired") in
  let prepare =
    Prepare.create (fun _ ->
      print_endline "firing async";
      Async.send async loop)
  in
  Prepare.start prepare loop;
  Async.start async loop;
  ignore (Loop.run loop Nowait);
  ignore (Loop.run loop Nowait);
  [%expect
    {|
    firing async
    async fired
    firing async
    async fired |}]
;;

let%expect_test "is_pending/is_active" =
  let loop = Loop.create () in
  let idle = Idle.create (fun _ -> print_endline "idle") in
  let print_status () =
    printf "pending = %b; active = %b\n" (Idle.is_pending idle) (Idle.is_active idle)
  in
  print_status ();
  Idle.start idle loop;
  print_status ();
  ignore (Loop.run loop Once);
  print_status ();
  Idle.stop idle loop;
  print_status ();
  [%expect
    {|
    pending = false; active = false
    pending = false; active = true
    idle
    pending = false; active = true
    pending = false; active = false |}]
;;

let%expect_test "destroy" =
  let loop = Loop.create () in
  let idle =
    Idle.create (fun idle ->
      print_endline "idle";
      Idle.stop idle loop)
  in
  Idle.start idle loop;
  ignore (Loop.run loop Once);
  assert (not (Idle.is_active idle));
  assert (not (Idle.is_pending idle));
  print_endline "destroying watcher";
  Idle.destroy idle;
  [%expect
    {|
    idle
    destroying watcher |}]
;;

let%expect_test "timer - stops automatically" =
  let loop = Loop.create () in
  let another = ref true in
  let timer =
    Timer.create ~after:immediately (fun t ->
      print_endline "timer fired";
      if !another
      then (
        another := false;
        Timer.start t loop))
  in
  Timer.start timer loop;
  Loop.run_until_done loop;
  [%expect
    {|
    timer fired
    timer fired |}]
;;

let%expect_test "input validation rejects invalid arguments instead of aborting" =
  let expect_invalid_arg label f =
    match f () with
    | () -> printf "%s: UNEXPECTED SUCCESS\n" label
    | exception Invalid_argument msg -> printf "%s: Invalid_argument (%s)\n" label msg
  in
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let neg = Time.Span.of_ns (-1) in
  expect_invalid_arg "timer negative repeat" (fun () ->
    ignore (Timer.create ~after:Time.Span.zero ~repeat:neg ignore));
  expect_invalid_arg "periodic negative interval" (fun () ->
    ignore
      (Periodic.create ignore (Regular { offset = Loop.now loop; interval = Some neg })));
  expect_invalid_arg "signal 0" (fun () -> ignore (Signal.create ignore ~signal:0));
  expect_invalid_arg "signal too large" (fun () ->
    ignore (Signal.create ignore ~signal:10000));
  expect_invalid_arg "feed_signal 0" (fun () -> Loop.feed_signal ~signal:0);
  expect_invalid_arg "feed_signal_event 0" (fun () ->
    Loop.feed_signal_event loop ~signal:0);
  expect_invalid_arg "embed non-embeddable select loop" (fun () ->
    ignore (Embed.create Automatic loop));
  Loop.destroy loop;
  [%expect
    {|
    timer negative repeat: Invalid_argument (Lev.Timer.create: negative repeat)
    periodic negative interval: Invalid_argument (Lev.Periodic.create: negative interval)
    signal 0: Invalid_argument (Lev: invalid signal number)
    signal too large: Invalid_argument (Lev: invalid signal number)
    feed_signal 0: Invalid_argument (Lev: invalid signal number)
    feed_signal_event 0: Invalid_argument (Lev: invalid signal number)
    embed non-embeddable select loop: Invalid_argument (Lev.Embed.create: loop backend is not embeddable) |}]
;;

let%expect_test "timer/again cancels start" =
  let loop = Loop.create () in
  let count = ref 0 in
  let timer =
    Timer.create ~after:immediately (fun _ ->
      incr count;
      printf "timer fired %d\n" !count)
  in
  Timer.start timer loop;
  Loop.run_until_done loop;
  [%expect {| timer fired 1 |}];
  Timer.start timer loop;
  Loop.run_until_done loop;
  [%expect {| timer fired 2 |}];
  (* again does nothing because timer isn't periodic *)
  Timer.again timer loop;
  Loop.run_until_done loop;
  [%expect {| |}]
;;

let%expect_test "timer/consecutive again" =
  let loop = Loop.create () in
  let now = Unix.time () in
  let timer =
    Timer.create ~after:(span_of_secs 1.0) (fun t ->
      printf "timer fired after %f\n" (Unix.time () -. now);
      Timer.stop t loop)
  in
  let control =
    let count = ref 3 in
    Timer.create ~after:immediately ~repeat:(span_of_secs 0.2) (fun t ->
      if !count = 0
      then Timer.stop t loop
      else (
        decr count;
        print_endline "resetting timer";
        Timer.again timer loop))
  in
  Timer.start timer loop;
  Timer.start control loop;
  Loop.run_until_done loop;
  [%expect
    {|
    resetting timer
    resetting timer
    resetting timer |}]
;;

exception Idle

let%expect_test "callback exception" =
  let loop = Loop.create () in
  let idle = Idle.create (fun _ -> raise Idle) in
  Idle.start idle loop;
  let with_idle () =
    try ignore (Loop.run loop Once) with
    | Idle -> print_endline "caught idle!"
  in
  with_idle ();
  with_idle ();
  [%expect
    {|
    caught idle!
    caught idle! |}]
;;

let%expect_test "unref" =
  let loop = Loop.create () in
  let check = Check.create (fun _ -> printf "only one iteration\n") in
  Check.start check loop;
  Loop.unref loop;
  ignore (Loop.run_until_done loop);
  [%expect
    {|
    only one iteration
  |}]
;;

let%expect_test "is_default" =
  printf "is_default(default) = %b\n" (Loop.is_default (Loop.default ()));
  printf "is_default(create) = %b\n" (Loop.is_default (Loop.create ()));
  [%expect
    {|
    is_default(default) = true
    is_default(create) = false
  |}]
;;

let%expect_test "watcher creation does not invoke callbacks eagerly" =
  let called = ref false in
  let p =
    Periodic.create
      (fun _ -> ())
      (Custom
         (fun _ ->
           called := true;
           fun ~now -> now))
  in
  Periodic.destroy p;
  if !called
  then print_endline "BUG: reschedule callback invoked during create"
  else print_endline "reschedule callback not invoked during create";
  [%expect {| reschedule callback not invoked during create |}]
;;

let expect_invalid_arg label f =
  match f () with
  | () -> printf "%s: UNEXPECTED SUCCESS\n" label
  | exception Invalid_argument msg -> printf "%s: Invalid_argument (%s)\n" label msg
;;

let%expect_test "watcher lifetime and loop checks" =
  let loop1 = Loop.create () in
  let loop2 = Loop.create () in
  let idle = Idle.create ignore in
  let idle2 = Idle.create ignore in
  let hash_before = Stdlib.Hashtbl.hash idle in
  let tbl = Stdlib.Hashtbl.create 4 in
  Stdlib.Hashtbl.add tbl idle "kept";
  Idle.start idle loop1;
  expect_invalid_arg "destroy active" (fun () -> Idle.destroy idle);
  expect_invalid_arg "start on other loop" (fun () -> Idle.start idle loop2);
  expect_invalid_arg "stop on other loop" (fun () -> Idle.stop idle loop2);
  Idle.stop idle loop1;
  Idle.destroy idle;
  Idle.destroy idle2;
  assert (Stdlib.Hashtbl.hash idle = hash_before);
  assert (Stdlib.Hashtbl.find tbl idle = "kept");
  assert (Stdlib.compare idle idle2 <> 0);
  expect_invalid_arg "double destroy" (fun () -> Idle.destroy idle);
  expect_invalid_arg "is_active after destroy" (fun () -> ignore (Idle.is_active idle));
  expect_invalid_arg "start after destroy" (fun () -> Idle.start idle loop1);
  Loop.destroy loop1;
  Loop.destroy loop2;
  [%expect
    {|
    destroy active: Invalid_argument (Lev.Watcher.destroy: watcher is active or pending)
    start on other loop: Invalid_argument (Lev.Watcher: watcher is associated with a different loop)
    stop on other loop: Invalid_argument (Lev.Watcher: watcher is associated with a different loop)
    double destroy: Invalid_argument (Lev.Watcher: watcher has been destroyed)
    is_active after destroy: Invalid_argument (Lev.Watcher: watcher has been destroyed)
    start after destroy: Invalid_argument (Lev.Watcher: watcher has been destroyed) |}]
;;

let%expect_test "loop lifetime guards" =
  let loop = Loop.create () in
  let loop_hash = Stdlib.Hashtbl.hash loop in
  let loop_tbl = Stdlib.Hashtbl.create 4 in
  Stdlib.Hashtbl.add loop_tbl loop "kept";
  let idle =
    Idle.create (fun idle ->
      expect_invalid_arg "destroy while running" (fun () -> Loop.destroy loop);
      Idle.stop idle loop)
  in
  Idle.start idle loop;
  Loop.run_until_done loop;
  Idle.destroy idle;
  let cleanup =
    Cleanup.create (fun _cleanup ->
      expect_invalid_arg "recursive destroy in cleanup" (fun () -> Loop.destroy loop))
  in
  Cleanup.start cleanup loop;
  Loop.destroy loop;
  Cleanup.destroy cleanup;
  assert (Stdlib.Hashtbl.hash loop = loop_hash);
  assert (Stdlib.Hashtbl.find loop_tbl loop = "kept");
  expect_invalid_arg "double destroy" (fun () -> Loop.destroy loop);
  expect_invalid_arg "now after destroy" (fun () -> ignore (Loop.now loop));
  expect_invalid_arg "run after destroy" (fun () -> ignore (Loop.run loop Nowait));
  let d1 = Loop.default () in
  let d2 = Loop.default () in
  assert (Stdlib.compare d1 d2 = 0);
  let d1_cleanup =
    Cleanup.create (fun _ ->
      expect_invalid_arg "default during destroy" (fun () -> ignore (Loop.default ())))
  in
  Cleanup.start d1_cleanup d1;
  Loop.destroy d1;
  Cleanup.destroy d1_cleanup;
  assert (Stdlib.compare d1 d2 = 0);
  assert (Stdlib.compare loop d1 <> 0);
  expect_invalid_arg "stale default handle" (fun () -> ignore (Loop.now d2));
  let d3 = Loop.default () in
  assert (Stdlib.compare d1 d3 <> 0);
  expect_invalid_arg "re-created default does not revive old handle" (fun () ->
    ignore (Loop.now d1));
  ignore (Loop.now d3);
  [%expect
    {|
    destroy while running: Invalid_argument (Lev.Loop.destroy: cannot destroy loop while running)
    recursive destroy in cleanup: Invalid_argument (Lev.Loop.destroy: loop is already being destroyed)
    double destroy: Invalid_argument (Lev.Loop: loop has been destroyed)
    now after destroy: Invalid_argument (Lev.Loop: loop has been destroyed)
    run after destroy: Invalid_argument (Lev.Loop: loop has been destroyed)
    default during destroy: Invalid_argument (Lev.Loop.default: default loop is being destroyed)
    stale default handle: Invalid_argument (Lev.Loop: loop has been destroyed)
    re-created default does not revive old handle: Invalid_argument (Lev.Loop: loop has been destroyed) |}]
;;

let%expect_test "callback exception preserves Loop.depth and Loop.destroy" =
  let loop = Loop.create () in
  let idle = Idle.create (fun _ -> raise Idle) in
  Idle.start idle loop;
  (try ignore (Loop.run loop Once) with
   | Idle -> ());
  printf "depth after callback exception = %d\n" (Loop.depth loop);
  Idle.stop idle loop;
  Idle.destroy idle;
  Loop.destroy loop;
  let cleanup_loop = Loop.create () in
  let cleanup = Cleanup.create (fun _ -> raise Idle) in
  Cleanup.start cleanup cleanup_loop;
  (try Loop.destroy cleanup_loop with
   | Idle -> ());
  (match Loop.now cleanup_loop with
   | _ -> print_endline "BUG: loop still alive after cleanup exception"
   | exception Invalid_argument _ ->
     print_endline "loop destroyed despite cleanup exception");
  [%expect
    {|
    depth after callback exception = 0
    loop destroyed despite cleanup exception |}]
;;

let%expect_test "periodic reschedule callback edge cases" =
  let loop = Loop.create () in
  let p_exn = Periodic.create ignore (Custom (fun _ ~now:_ -> raise Idle)) in
  (try Periodic.start p_exn loop with
   | Idle -> print_endline "caught reschedule exception on start");
  printf "active after failed start = %b\n" (Periodic.is_active p_exn);
  Periodic.destroy p_exn;
  let p_past =
    Periodic.create
      ignore
      (Custom
         (fun _ ~now -> Time.of_ns (Time.to_ns now - Time.Span.to_ns (span_of_secs 1.0))))
  in
  expect_invalid_arg "reschedule in past" (fun () -> Periodic.start p_past loop);
  printf "active after past reschedule = %b\n" (Periodic.is_active p_past);
  Periodic.destroy p_past;
  let fired = ref 0 in
  let p_now =
    Periodic.create
      (fun p ->
         incr fired;
         Periodic.stop p loop)
      (Custom (fun _ ~now -> now))
  in
  Periodic.start p_now loop;
  Loop.run_until_done loop;
  printf "fired returning now = %d\n" !fired;
  Periodic.destroy p_now;
  Loop.destroy loop;
  [%expect
    {|
    caught reschedule exception on start
    active after failed start = false
    reschedule in past: Invalid_argument (Lev.Periodic: reschedule callback returned time in the past)
    active after past reschedule = false
    fired returning now = 1 |}]
;;

let%expect_test "callback exception stops remaining callbacks in the same tick" =
  let loop = Loop.create () in
  let idle_calls = ref 0 in
  let cb _ =
    incr idle_calls;
    if !idle_calls = 1 then raise Idle
  in
  let i1 = Idle.create cb in
  let i2 = Idle.create cb in
  Idle.start i1 loop;
  Idle.start i2 loop;
  (try ignore (Loop.run loop Once) with
   | Idle -> ());
  printf "idle callbacks invoked = %d\n" !idle_calls;
  Idle.stop i1 loop;
  Idle.stop i2 loop;
  Idle.destroy i1;
  Idle.destroy i2;
  let periodic_cb_ran = ref false in
  let resched_calls = ref 0 in
  let p =
    Periodic.create
      (fun _ -> periodic_cb_ran := true)
      (Custom
         (fun _ ~now ->
           incr resched_calls;
           if !resched_calls = 1 then now else raise Idle))
  in
  Periodic.start p loop;
  (try ignore (Loop.run loop Once) with
   | Idle -> ());
  printf "periodic callback ran after reschedule exception = %b\n" !periodic_cb_ran;
  Periodic.stop p loop;
  Periodic.destroy p;
  let cleanup_calls = ref 0 in
  let cleanup_cb _ =
    incr cleanup_calls;
    if !cleanup_calls = 1 then raise Idle
  in
  let c1 = Cleanup.create cleanup_cb in
  let c2 = Cleanup.create cleanup_cb in
  Cleanup.start c1 loop;
  Cleanup.start c2 loop;
  (try Loop.destroy loop with
   | Idle -> ());
  printf "cleanup callbacks invoked = %d\n" !cleanup_calls;
  Cleanup.destroy c1;
  Cleanup.destroy c2;
  [%expect
    {|
    idle callbacks invoked = 1
    periodic callback ran after reschedule exception = false
    cleanup callbacks invoked = 2 |}]
;;
