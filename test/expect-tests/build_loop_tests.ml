open Stdune
open Fiber.O
module Build_loop = Dune_engine.Build_loop

let () = Dune_tests_common.init ()

let run fiber =
  Fiber.run fiber ~iter:(fun () ->
    Code_error.raise "unexpected scheduler suspension in build_loop_tests" [])
;;

let%expect_test "run_memo waits for in-flight query before calling Memo.reset" =
  let created_build_dir = not (Path.build_dir_exists ()) in
  if created_build_dir then Path.mkdir_p Path.build_dir;
  Exn.protect
    ~finally:(fun () -> if created_build_dir then Path.rm_rf Path.build_dir)
    ~f:(fun () ->
      let t = Build_loop.create () in
      let started = Fiber.Ivar.create () in
      let release = Fiber.Ivar.create () in
      let reset_query_finished = ref false in
      let value = ref "before" in
      let memo =
        Memo.create
          "build_loop_test_node"
          ~input:(module Unit)
          (fun () ->
             let v = !value in
             let open Memo.O in
             let+ () =
               Memo.of_reproducible_fiber
                 (let open Fiber.O in
                  let* () = Fiber.Ivar.maybe_fill started () in
                  Fiber.Ivar.read release)
             in
             v)
      in
      let first, (second, reset_waited) =
        run
          (Fiber.fork_and_join
             (fun () -> Build_loop.run_memo t (Memo.exec memo ()))
             (fun () ->
                let* () = Fiber.Ivar.read started in
                value := "after";
                let* () = Build_loop.simulate_file_watcher_queue_overflow t in
                Fiber.fork_and_join
                  (fun () ->
                     let+ v = Build_loop.run_memo t (Memo.exec memo ()) in
                     reset_query_finished := true;
                     v)
                  (fun () ->
                     let waited = not !reset_query_finished in
                     let+ () = Fiber.Ivar.fill release () in
                     waited)))
      in
      printfn "reset waited: %b" reset_waited;
      printfn "first: %s" first;
      printfn "second: %s" second);
  [%expect
    {|
    reset waited: true
    first: before
    second: after |}]
;;
