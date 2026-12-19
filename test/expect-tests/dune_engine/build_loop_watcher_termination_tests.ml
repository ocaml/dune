open Stdune
open Dune_scheduler

let () = Dune_tests_common.init ()

let config =
  Clflags.display := Short;
  { Scheduler.Config.concurrency = 1
  ; print_ctrl_c_warning = false
  ; watch_exclusions = []
  }
;;

let%expect_test "Build_loop.run fails on unexpected file watcher termination" =
  let outcome =
    try
      let () =
        Scheduler.Run.go
          ~timeout:(Time.Span.of_secs 2.)
          config
          ~file_watcher:Automatic
          (fun () ->
             let build_loop = Dune_engine.Build_loop.create () in
             Dune_engine.Build_loop.run build_loop (fun () ->
               let watcher = Option.value_exn (Scheduler.file_watcher ()) in
               File_watcher.close watcher;
               Fiber.Ivar.read (Fiber.Ivar.create ())))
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
    Error: File watcher terminated unexpectedly.
    shutdown: failure
    |}]
;;
