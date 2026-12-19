open Stdune
open Fiber.O
open Dune_engine
open Dune_scheduler

let () = Dune_tests_common.init ()

let config =
  Clflags.display := Quiet;
  { Scheduler.Config.concurrency = 1
  ; print_ctrl_c_warning = false
  ; watch_exclusions = []
  }
;;

let show_state = function
  | Build_system.State.Initializing -> "Initializing"
  | Building _ -> "Building"
  | Restarting_current_build -> "Restarting_current_build"
  | Build_succeeded__now_waiting_for_changes -> "Build_succeeded__now_waiting_for_changes"
  | Build_failed__now_waiting_for_changes -> "Build_failed__now_waiting_for_changes"
;;

let rec wait_until_idle build_loop =
  match Build_loop.current_run_id build_loop with
  | None -> Fiber.return ()
  | Some _ ->
    let* () = Scheduler.sleep (Time.Span.of_secs 0.005) in
    wait_until_idle build_loop
;;

let%expect_test
    "Build_loop sticky_built_at when RPC request arrives during build completion"
  =
  Path.mkdir_p (Path.build Path.Build.root);
  (try
     Scheduler.Run.go
       ~timeout:(Time.Span.of_secs 5.)
       config
       ~file_watcher:No_watcher
       (fun () ->
          let build_loop = Build_loop.create () in
          Build_loop.run build_loop (fun () ->
            let sticky_runs = ref 0 in
            let run1_started = Fiber.Ivar.create () in
            let allow_run1_finish = Fiber.Ivar.create () in
            let rpc_started = Fiber.Ivar.create () in
            let sticky_goal =
              Action_builder.of_memo
                (Memo.of_thunk (fun () ->
                   Memo.of_non_reproducible_fiber
                     (let* () = Fiber.return () in
                      incr sticky_runs;
                      let n = !sticky_runs in
                      printfn "sticky run %d" n;
                      if n = 1
                      then
                        let* () = Fiber.Ivar.fill run1_started () in
                        Fiber.Ivar.read allow_run1_finish
                      else Fiber.return ())))
            in
            let rpc_goal =
              Action_builder.of_memo
                (Memo.of_thunk (fun () ->
                   Memo.of_non_reproducible_fiber
                     (let* () = Fiber.return () in
                      let build = Option.value_exn (Process.Build.get ()) in
                      let* () = Fiber.Ivar.fill rpc_started () in
                      let never = Fiber.Ivar.create () in
                      let+ (), outcome =
                        Fiber.Cancel.with_handler
                          (Process.Build.cancellation build)
                          ~on_cancel:(fun () -> Fiber.Ivar.fill never ())
                          (fun () -> Fiber.Ivar.read never)
                      in
                      match outcome with
                      | Cancelled () ->
                        raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled)
                      | Not_cancelled -> ())))
            in
            Fiber.fork_and_join_unit
              (fun () ->
                 Build_loop.poll
                   build_loop
                   ~action_runner:None
                   ~sticky_goal:(Some sticky_goal))
              (fun () ->
                 let session_id = Rpc.Server.Session.Id.gen () in
                 let* () = Fiber.Ivar.read run1_started in
                 let* () =
                   Fiber.fork_and_join_unit
                     (fun () ->
                        let+ _outcome =
                          Build_loop.submit_rpc_request
                            build_loop
                            ~session_id
                            ~request_id:(Dune_rpc.Private.Id.make (Atom "1"))
                            ~build:rpc_goal
                        in
                        ())
                     (fun () ->
                        let* () = Fiber.Ivar.fill allow_run1_finish () in
                        let* () = Fiber.Ivar.read rpc_started in
                        Build_loop.cancel_rpc_requests_by_session build_loop ~session_id)
                 in
                 let+ () = wait_until_idle build_loop in
                 printfn "sticky_runs: %d" !sticky_runs;
                 printfn "state: %s" (show_state !Build_system.state);
                 Scheduler.shutdown `Ok)))
   with
   | Shutdown.E Requested -> ());
  [%expect
    {|
    sticky run 1
    sticky run 2
    sticky run 3
    Success, waiting for filesystem changes...
    sticky_runs: 3
    state: Build_succeeded__now_waiting_for_changes
    |}]
;;
