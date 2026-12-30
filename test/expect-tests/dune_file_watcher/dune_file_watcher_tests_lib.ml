let printf = Printf.printf

open Base
open Stdune

let init () =
  let tmp_dir = Stdlib.Filename.concat (Unix.getcwd ()) "working-dir" in
  let () =
    try Unix.mkdir tmp_dir 0o777 with
    | _ -> ()
  in
  Unix.chdir tmp_dir;
  Path.set_root (Path.External.of_string tmp_dir);
  Path.Build.set_build_dir (Path.Outside_build_dir.of_string "_build")
;;

let create_watcher ?fsevents_debounce ~watch_exclusions () =
  let mutex = Mutex.create () in
  let events_buffer = ref [] in
  let try_to_get_events () =
    Mutex.protect mutex (fun () ->
      match !events_buffer with
      | [] -> None
      | events ->
        events_buffer := [];
        Some events)
  in
  let event_queue = Dune_scheduler.Event.Queue.create () in
  let watcher =
    Dune_scheduler.File_watcher.create
      ?fsevents_debounce
      ~watch_exclusions
      ~event_queue
      ()
  in
  let rec read_events () =
    let open Fiber.O in
    Dune_scheduler.File_watcher.read watcher
    >>= function
    | None -> Fiber.return ()
    | Some events ->
      let events =
        List.map events ~f:(function
          | Dune_scheduler.Event.File_watcher_event.Fs_memo_event event -> event
          | Queue_overflow -> assert false)
      in
      Mutex.protect mutex (fun () -> events_buffer := !events_buffer @ events);
      read_events ()
  in
  let (_ : Thread.t) =
    let iter () =
      match Dune_scheduler.Event.Queue.next event_queue with
      | Fiber_fill_ivar fill -> [ fill ]
      | Shutdown _ | Job_complete_ready -> assert false
    in
    Thread.create (fun () -> Fiber.run (read_events ()) ~iter) ()
  in
  watcher, try_to_get_events
;;

let retry_loop (type a) ~period ~timeout ~(f : unit -> a option) : a option =
  let t0 = Time.now () in
  let rec loop () =
    match f () with
    | Some res -> Some res
    | None ->
      let t1 = Time.now () in
      if Base.Float.( < ) (Time.Span.to_secs (Time.diff t1 t0)) timeout
      then (
        Thread.delay period;
        loop ())
      else None
  in
  loop ()
;;

let get_events ~try_to_get_events ~expected =
  let collected = ref [] in
  let done_collecting =
    match expected with
    | 0 -> Some `Enough
    | n ->
      assert (n > 0);
      retry_loop ~period:0.01 ~timeout:3.0 ~f:(fun () ->
        let open Option.O in
        let* events = try_to_get_events () in
        collected := !collected @ events;
        if List.length !collected >= expected then Some `Enough else None)
  in
  match done_collecting with
  | None -> !collected, `Not_enough
  | Some `Enough ->
    Thread.delay 0.02;
    (match try_to_get_events () with
     | Some events -> collected := !collected @ events
     | None -> ());
    !collected, if List.length !collected > expected then `Too_many else `Ok
;;

let print_events ~try_to_get_events ~expected =
  let events, status = get_events ~try_to_get_events ~expected in
  List.iter events ~f:(fun event ->
    Dune_scheduler.Event.Fs_memo_event.to_dyn event
    |> Dyn.to_string
    |> Stdio.print_endline);
  match status with
  | `Ok -> ()
  | `Not_enough ->
    printf
      "Timed out waiting for more events: expected %d, saw %d\n"
      expected
      (List.length events)
  | `Too_many ->
    printf
      "Got more events than expected: expected %d, saw %d\n"
      expected
      (List.length events)
;;

let run_with_watcher ?fsevents_debounce ~watch_exclusions f =
  let open Fiber.O in
  let event_queue = Dune_scheduler.Event.Queue.create () in
  let async_io = Dune_scheduler.Async_io.create event_queue in
  let thread_pool =
    lazy (Dune_scheduler.For_benchmarks.Thread_pool.create ~min_workers:0 ~max_workers:4)
  in
  let watcher =
    Dune_scheduler.File_watcher.create
      ?fsevents_debounce
      ~watch_exclusions
      ~event_queue
      ()
  in
  let events_buffer = ref [] in
  let drain_events () =
    let events = !events_buffer in
    events_buffer := [];
    events
  in
  let flush () =
    let sync = Dune_scheduler.File_watcher.start_sync watcher in
    let timer = ref None in
    let rec retry () =
      Dune_scheduler.File_watcher.retry_sync watcher sync
      >>= function
      | `Finished -> Fiber.return ()
      | `Wait_for delay ->
        let sleep = Dune_scheduler.Async_io.sleep async_io delay in
        timer := Some sleep;
        Dune_scheduler.Async_io.Task.await sleep
        >>= (function
         | Ok () -> retry ()
         | Error `Cancelled -> Fiber.return ())
    in
    let* () =
      Fiber.fork_and_join_unit retry (fun () ->
        Fiber.finalize
          (fun () -> Dune_scheduler.File_watcher.Sync.await sync)
          ~finally:(fun () ->
            match !timer with
            | None -> Fiber.return ()
            | Some timer -> Dune_scheduler.Async_io.Task.cancel timer))
    in
    Dune_scheduler.File_watcher.flush_streams watcher ~thread_pool
  in
  let rec read_events () =
    Dune_scheduler.File_watcher.read watcher
    >>= function
    | None -> Fiber.return ()
    | Some events ->
      events_buffer := !events_buffer @ events;
      read_events ()
  in
  let iter () =
    match Dune_scheduler.Event.Queue.next event_queue with
    | Fiber_fill_ivar fill -> [ fill ]
    | Shutdown _ | Job_complete_ready ->
      Code_error.raise "unexpected scheduler event in file watcher test" []
  in
  Exn.protect
    ~finally:(fun () -> Dune_scheduler.Async_io.shutdown async_io)
    ~f:(fun () ->
      Fiber.run
        ~iter
        (Fiber.fork_and_join_unit read_events (fun () ->
           Fiber.finalize
             (fun () -> f ~watcher ~flush ~drain_events)
             ~finally:(fun () ->
               Dune_scheduler.File_watcher.shutdown watcher;
               Fiber.return ()))))
;;
