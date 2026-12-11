open Stdune
module Monitor_state = Dune_monitor.Monitor_state
module Trace_event = Dune_monitor.Trace_event
module Diagnostic = Dune_rpc.Private.Diagnostic
module Job = Dune_rpc.Private.Job
module Progress = Dune_rpc.Private.Progress

let pp_to_string pp =
  let buf = Buffer.create 64 in
  let fmt = Format.formatter_of_buffer buf in
  Format.pp_set_margin fmt max_int;
  Pp.to_fmt fmt (Pp.map_tags (Pp.hbox pp) ~f:(fun _ -> ()));
  Format.pp_print_flush fmt ();
  Buffer.contents buf
;;

let make_diag id msg : Diagnostic.t =
  { targets = []
  ; id = Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let make_job id pid desc : Job.t =
  { id = Job.Id.create id; pid; description = Pp.verbatim desc; started_at = 10.0 }
;;

let%expect_test "status formatting across connection and progress states" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  let show label =
    let tui = pp_to_string (Lwd.quick_sample root) in
    let plain = pp_to_string (Monitor_state.format_status_plain state) in
    printfn "%s: tui=%S plain=%S" label tui plain
  in
  Monitor_state.set_connection state (Waiting { attempt = 0 });
  show "wait0";
  Monitor_state.set_connection state (Waiting { attempt = 1 });
  show "wait1";
  Monitor_state.set_connection state (Waiting { attempt = 3 });
  show "wait3";
  Monitor_state.set_connection state (Waiting { attempt = 4 });
  show "wait4";
  Monitor_state.set_connection state Disconnected;
  show "disconnected";
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Waiting;
  show "connected-waiting";
  Monitor_state.set_progress
    state
    (In_progress
       { complete = 0
       ; remaining = 0
       ; failed = 0
       ; running_jobs = 0
       ; goals = 0
       ; run = None
       ; started_at = None
       ; action_duration = 0.0
       });
  show "in-progress-empty";
  Monitor_state.apply_jobs
    state
    [ Start (make_job 1 100 "a"); Start (make_job 2 101 "b") ];
  Monitor_state.set_progress
    state
    (In_progress
       { complete = 3
       ; remaining = 1
       ; failed = 2
       ; running_jobs = 1
       ; goals = 1
       ; run = Some 1
       ; started_at = None
       ; action_duration = 0.0
       });
  show "in-progress-max-jobs";
  Monitor_state.set_progress state Interrupted;
  show "interrupted";
  Monitor_state.set_progress state Success;
  show "success";
  Monitor_state.set_progress state Failed;
  show "failed-0";
  ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "e1") ]);
  show "failed-1";
  ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 2 "e2") ]);
  show "failed-2";
  Lwd.quick_release root;
  [%expect
    {|
    wait0: tui="Waiting for RPC server" plain="Waiting for RPC server..."
    wait1: tui="Waiting for RPC server." plain="Waiting for RPC server..."
    wait3: tui="Waiting for RPC server..." plain="Waiting for RPC server..."
    wait4: tui="Waiting for RPC server" plain="Waiting for RPC server..."
    disconnected: tui="Lost connection to server." plain="Lost connection to server."
    connected-waiting: tui="Initializing..." plain="Initializing..."
    in-progress-empty: tui="Done: 0% (0/0, 0 left) (jobs: 0)" plain="Done: 0% (0/0, 0 left) (jobs: 0)"
    in-progress-max-jobs: tui="Done: 75% (3/4, 1 left) (failed: 2) (jobs: 2) [#1]" plain="Done: 75% (3/4, 1 left) (failed: 2) (jobs: 2) [#1]"
    interrupted: tui="Restarting current build..." plain="Restarting current build..."
    success: tui="Success, waiting for filesystem changes..." plain="Success, waiting for filesystem changes..."
    failed-0: tui="Build failed, waiting for filesystem changes..." plain="Build failed, waiting for filesystem changes..."
    failed-1: tui="Had 1 error, waiting for filesystem changes..." plain="Had 1 error, waiting for filesystem changes..."
    failed-2: tui="Had 2 errors, waiting for filesystem changes..." plain="Had 2 errors, waiting for filesystem changes..." |}]
;;

let%expect_test "diagnostics, jobs, clear_rpc_state, and trace ring cap" =
  let state = Monitor_state.create () in
  let d1 = make_diag 1 "one" in
  let d2 = make_diag 2 "two" in
  let d1_updated = make_diag 1 "one-v2" in
  let show_mode = function
    | `Add_only ds -> Printf.sprintf "add_only(%d)" (List.length ds)
    | `Refresh -> "refresh"
  in
  printfn
    "add 1,2: %s"
    (show_mode (Monitor_state.apply_diagnostics state [ Add d1; Add d2 ]));
  printfn
    "update 1: %s count=%d"
    (show_mode (Monitor_state.apply_diagnostics state [ Add d1_updated ]))
    (List.length (Monitor_state.current_diagnostics state));
  printfn
    "mixed remove+add: %s count=%d"
    (show_mode
       (Monitor_state.apply_diagnostics state [ Remove d2; Add (make_diag 3 "three") ]))
    (List.length (Monitor_state.current_diagnostics state));
  Monitor_state.apply_jobs
    state
    [ Start (make_job 1 10 "a"); Start (make_job 2 20 "b"); Stop (Job.Id.create 1) ];
  printfn "jobs after stop: %d" (Monitor_state.current_job_count state);
  Monitor_state.clear_rpc_state state;
  printfn
    "after clear: diags=%d jobs=%d"
    (List.length (Monitor_state.current_diagnostics state))
    (Monitor_state.current_job_count state);
  Monitor_state.set_trace_path
    state
    (Some (Path.External.of_string "/ws/_build/trace.csexp"));
  let make_ev i =
    let sexp =
      if i mod 3 = 0
      then
        Csexp.List
          [ Atom "cache"
          ; Atom "hit"
          ; Atom (Int.to_string i)
          ; List [ Atom "head"; Atom "a" ]
          ]
      else if i mod 3 = 1
      then
        Csexp.List
          [ Atom "cache"
          ; Atom "miss"
          ; Atom (Int.to_string i)
          ; List [ Atom "head"; Atom "b" ]
          ]
      else
        Csexp.List
          [ Atom "gc"
          ; Atom "gc"
          ; Atom (Int.to_string i)
          ; List [ Atom "heap_words"; Atom (Int.to_string (i * 10)) ]
          ]
    in
    Trace_event.of_sexp sexp |> Option.value_exn
  in
  let batch = List.init 550 ~f:make_ev in
  Monitor_state.add_trace_events state batch;
  let evs_root = Lwd.observe (Monitor_state.trace_events state) in
  let sum_root = Lwd.observe (Monitor_state.trace_summary state) in
  let evs = Lwd.quick_sample evs_root in
  let sum = Lwd.quick_sample sum_root in
  let hits, misses =
    match sum.cache_stats with
    | None -> 0, 0
    | Some { hits; misses } -> hits, misses
  in
  printfn
    "retained=%d total=%d hits=%d misses=%d heap=%s path=%s"
    (List.length evs)
    sum.total_events
    hits
    misses
    (Option.map sum.last_heap ~f:Trace_event.Byte_size.to_string
     |> Option.value ~default:"none")
    (Option.map sum.trace_path ~f:Path.External.to_string |> Option.value ~default:"none");
  Monitor_state.reset_trace state;
  let sum_after = Lwd.quick_sample sum_root in
  printfn
    "after reset: retained=%d total=%d path=%s"
    (List.length (Lwd.quick_sample evs_root))
    sum_after.total_events
    (Option.map sum_after.trace_path ~f:Path.External.to_string
     |> Option.value ~default:"none");
  Lwd.quick_release evs_root;
  Lwd.quick_release sum_root;
  [%expect
    {|
    add 1,2: add_only(2)
    update 1: add_only(1) count=2
    mixed remove+add: refresh count=2
    jobs after stop: 1
    after clear: diags=0 jobs=0
    retained=500 total=550 hits=184 misses=183 heap=43.84kB path=/ws/_build/trace.csexp
    after reset: retained=0 total=0 path=/ws/_build/trace.csexp |}]
;;

let%expect_test "disconnect clears running jobs while preserving diagnostics" =
  let state = Monitor_state.create () in
  Monitor_state.set_connection state Connected;
  ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 1 "still readable") ]);
  Monitor_state.apply_jobs state [ Start (make_job 1 4242 "ocamlopt") ];
  Monitor_state.set_connection state Disconnected;
  printfn
    "after disconnect: diags=%d jobs=%d"
    (List.length (Monitor_state.current_diagnostics state))
    (Monitor_state.current_job_count state);
  [%expect {| after disconnect: diags=1 jobs=0 |}]
;;

let%expect_test
    "status bar formats live timing, parallelism, goals, and completed summary"
  =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_now state (Time.of_epoch_secs 104.0);
  Monitor_state.set_progress
    state
    (In_progress
       { complete = 6
       ; remaining = 4
       ; failed = 0
       ; running_jobs = 4
       ; goals = 2
       ; run = Some 14
       ; started_at = Some 100.0
       ; action_duration = 12.0
       });
  printfn "in-progress: %s" (pp_to_string (Lwd.quick_sample root));
  printfn "is_in_progress: %b" (Monitor_state.is_in_progress state);
  Monitor_state.set_now state (Time.of_epoch_secs 105.0);
  Monitor_state.set_progress state Success;
  printfn "completed tui: %s" (pp_to_string (Lwd.quick_sample root));
  printfn "completed plain: %s" (pp_to_string (Monitor_state.format_status_plain state));
  printfn "is_in_progress: %b" (Monitor_state.is_in_progress state);
  Lwd.quick_release root;
  [%expect
    {|
    in-progress: Done: 60% (6/10, 4 left) (jobs: 4) [2 goals] [4.0s] [3.0x] [#14]
    is_in_progress: true
    completed tui: Success, waiting for filesystem changes... [5.0s] [2.4x] [#14]
    completed plain: Success, waiting for filesystem changes...
    is_in_progress: false |}]
;;

let%expect_test "rpc health latency and unresponsive indicator in status bar" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  let show label =
    let tui = pp_to_string (Lwd.quick_sample root) in
    let plain = pp_to_string (Monitor_state.format_status_plain state) in
    printfn "%s: tui=%S plain=%S" label tui plain
  in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Success;
  show "unknown";
  Monitor_state.set_rpc_health state (Healthy { latency = Time.Span.of_secs 0.012 });
  show "healthy";
  Monitor_state.set_rpc_health state (Healthy { latency = Time.Span.of_secs 0.750 });
  show "slow";
  Monitor_state.set_rpc_health state (Unresponsive { pending = Time.Span.of_secs 4.0 });
  show "unresponsive";
  Monitor_state.set_connection state Disconnected;
  Monitor_state.set_connection state Connected;
  show "after disconnect";
  Lwd.quick_release root;
  [%expect
    {|
    unknown: tui="Success, waiting for filesystem changes..." plain="Success, waiting for filesystem changes..."
    healthy: tui="Success, waiting for filesystem changes... [rpc: 12ms]" plain="Success, waiting for filesystem changes..."
    slow: tui="Success, waiting for filesystem changes... [rpc: 750ms]" plain="Success, waiting for filesystem changes..."
    unresponsive: tui="Success, waiting for filesystem changes... [rpc: unresponsive (4s)]" plain="Success, waiting for filesystem changes..."
    after disconnect: tui="Success, waiting for filesystem changes..." plain="Success, waiting for filesystem changes..." |}]
;;

let%expect_test "build rounds history caps at 100 and clears on reset_trace" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.build_rounds state) in
  let list xs = Csexp.List xs in
  let atom s = Csexp.Atom s in
  let events =
    List.init 105 ~f:(fun i ->
      Trace_event.of_sexp
        (list
           [ atom "build"
           ; atom "build-start"
           ; atom (Int.to_string i)
           ; list [ atom "run_id"; atom (Int.to_string (i + 1)) ]
           ])
      |> Option.value_exn)
  in
  Monitor_state.add_trace_events state events;
  let rounds = Lwd.quick_sample root in
  printfn
    "count=%d newest=%d oldest=%d"
    (List.length rounds)
    (Trace_event.Run_id.to_int (List.hd rounds).run_id)
    (Trace_event.Run_id.to_int (List.last rounds |> Option.value_exn).run_id);
  Monitor_state.reset_trace state;
  printfn "after reset=%d" (List.length (Lwd.quick_sample root));
  Lwd.quick_release root;
  [%expect
    {|
    count=100 newest=105 oldest=6
    after reset=0 |}]
;;

let%expect_test
    "slowest actions keep top 25 descending and active processes clear on finish"
  =
  let state = Monitor_state.create () in
  let active_root = Lwd.observe (Monitor_state.active_processes state) in
  let slow_root = Lwd.observe (Monitor_state.slowest_actions state) in
  let list xs = Csexp.List xs in
  let atom s = Csexp.Atom s in
  let start_ev =
    Trace_event.of_sexp
      (list
         [ atom "process"
         ; atom "start"
         ; atom "100"
         ; list [ atom "pid"; atom "777" ]
         ; list [ atom "prog"; atom "ocamlopt" ]
         ; list [ atom "target_files"; list [ atom "foo.cmx" ] ]
         ])
    |> Option.value_exn
  in
  Monitor_state.add_trace_events state [ start_ev ];
  printfn "active after start=%d" (Int.Map.cardinal (Lwd.quick_sample active_root));
  let finishes =
    List.init 30 ~f:(fun i ->
      let dur_ns = Int64.mul (Int64.of_int (i + 1)) 10_000_000L in
      Trace_event.of_sexp
        (list
           [ atom "process"
           ; atom "finish"
           ; list [ atom "200"; atom (Int64.to_string dur_ns) ]
           ; list [ atom "pid"; atom (Int.to_string (777 + i)) ]
           ; list [ atom "prog"; atom (Printf.sprintf "cmd_%d" i) ]
           ])
      |> Option.value_exn)
  in
  Monitor_state.add_trace_events state finishes;
  let slowest = Lwd.quick_sample slow_root in
  printfn
    "active after finish=%d slowest=%d top=%s bottom=%s"
    (Int.Map.cardinal (Lwd.quick_sample active_root))
    (List.length slowest)
    (List.hd slowest).label
    (List.last slowest |> Option.value_exn).label;
  Lwd.quick_release active_root;
  Lwd.quick_release slow_root;
  [%expect
    {|
    active after start=1
    active after finish=0 slowest=25 top=cmd_29 bottom=cmd_5 |}]
;;
