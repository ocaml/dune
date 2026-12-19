module Thread_pool = Dune_scheduler.For_tests.Thread_pool

let%expect_test "failed task updates worker accounting" =
  let running, dead, mutex_unlocked =
    Thread_pool.For_tests.run_failing_task ~min_workers:0 ~max_workers:1
  in
  Printf.printf "running: %d\n" running;
  Printf.printf "dead: %d\n" dead;
  Printf.printf "mutex unlocked: %b\n" mutex_unlocked;
  [%expect
    {|
    running: 0
    dead: 1
    mutex unlocked: true |}]
;;

let%expect_test "queued work beyond idle capacity needs a worker" =
  let one =
    Thread_pool.For_tests.needs_worker_after_queued
      ~min_workers:0
      ~max_workers:2
      ~idle:1
      ~running:1
      ~queued:1
  in
  let two =
    Thread_pool.For_tests.needs_worker_after_queued
      ~min_workers:0
      ~max_workers:2
      ~idle:1
      ~running:1
      ~queued:2
  in
  Printf.printf "one task: %b\n" one;
  Printf.printf "two tasks: %b\n" two;
  [%expect
    {|
    one task: false
    two tasks: true |}]
;;
