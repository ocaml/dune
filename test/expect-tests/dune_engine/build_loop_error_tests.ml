open Stdune
open Fiber.O
open Dune_scheduler

let () = Dune_tests_common.init ()

let config =
  Clflags.display := Short;
  { Scheduler.Config.concurrency = 1
  ; print_ctrl_c_warning = false
  ; watch_exclusions = []
  }
;;

let%expect_test "Build_loop.run preserves uncaught errors and runs outer cleanup" =
  let outcome =
    try
      let () =
        Scheduler.Run.go
          ~timeout:(Time.Span.of_secs 10.)
          config
          ~file_watcher:Automatic
          (fun () ->
             let build_loop = Dune_engine.Build_loop.create () in
             Fiber.finalize
               (fun () ->
                  Dune_engine.Build_loop.run build_loop (fun () ->
                    let* () = Fiber.return () in
                    User_error.raise [ Pp.text "boom" ]))
               ~finally:(fun () ->
                 print_endline "cleanup start";
                 let+ () = Scheduler.sleep (Time.Span.of_secs 0.01) in
                 print_endline "cleanup done"))
      in
      "ok"
    with
    | Shutdown.E Requested -> "shutdown: requested"
    | Shutdown.E Failure -> "shutdown: failure"
    | Dune_util.Report_error.Already_reported -> "already_reported"
  in
  print_endline outcome;
  [%expect
    {|
    cleanup start
    cleanup done
    Error: boom
    already_reported
    |}]
;;
