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

let show_run_id = function
  | None -> "None"
  | Some Run_id.Batch -> "Batch"
  | Some (Watch n) -> sprintf "Watch %d" n
;;

let rec wait_until_idle build_loop =
  match Build_loop.current_run_id build_loop with
  | None -> Fiber.return ()
  | Some _ ->
    let* () = Scheduler.sleep (Time.Span.of_secs 0.005) in
    wait_until_idle build_loop
;;

let%expect_test "Build_system.state during post-build file watcher flush" =
  (try
     Scheduler.Run.go
       ~timeout:(Time.Span.of_secs 5.)
       config
       ~file_watcher:Automatic
       (fun () ->
          let build_loop = Build_loop.create () in
          Build_loop.run build_loop (fun () ->
            Fiber.fork_and_join_unit
              (fun () -> Build_loop.poll build_loop ~action_runner:None ~sticky_goal:None)
              (fun () ->
                 let* _outcome =
                   Build_loop.submit_rpc_request
                     build_loop
                     ~session_id:(Rpc.Server.Session.Id.gen ())
                     ~request_id:(Dune_rpc.Private.Id.make (Atom "1"))
                     ~build:(Action_builder.return ())
                 in
                 printfn
                   "on rpc completion: run=%s state=%s"
                   (show_run_id (Build_loop.current_run_id build_loop))
                   (show_state !Build_system.state);
                 let+ () = wait_until_idle build_loop in
                 printfn
                   "after idle: run=%s state=%s"
                   (show_run_id (Build_loop.current_run_id build_loop))
                   (show_state !Build_system.state);
                 Scheduler.shutdown `Ok)))
   with
   | Shutdown.E Requested -> ());
  [%expect
    {|
    on rpc completion: run=Watch 1 state=Build_succeeded__now_waiting_for_changes
    Success, waiting for filesystem changes...
    after idle: run=None state=Build_succeeded__now_waiting_for_changes
    |}]
;;
