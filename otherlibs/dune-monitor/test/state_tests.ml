open Stdune
open Test_helpers
module Drawing = Dune_monitor.Drawing
module Monitor_state = Dune_monitor.Monitor_state
module Trace_event = Dune_monitor.Trace_event
module Diagnostic = Dune_rpc.Private.Diagnostic
module Job = Dune_rpc.Private.Job
module Progress = Dune_rpc.Private.Progress

let pp_to_string pp = Drawing.pp_to_plain_string ~margin:max_int (Pp.hbox pp)

let show_status state root label =
  let tui = pp_to_string (Lwd.quick_sample root) in
  let plain = pp_to_string (Monitor_state.format_status_plain state) in
  printfn "%s: tui=%S plain=%S" label tui plain
;;

let%expect_test "status formatting across connection and progress states" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  let show = show_status state root in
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
  Monitor_state.set_progress state (In_progress.to_progress In_progress.default);
  show "in-progress-empty";
  Monitor_state.apply_jobs
    state
    [ Start (make_job 1 100 "a"); Start (make_job 2 101 "b") ];
  Monitor_state.set_progress
    state
    (In_progress.to_progress
       { In_progress.default with
         complete = 3
       ; remaining = 1
       ; failed = 2
       ; running_jobs = 1
       ; goals = 1
       ; run = Some 1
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

let%expect_test "failed status ignores warning diagnostics" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  let show label =
    let tui = pp_to_string (Lwd.quick_sample root) in
    let plain = pp_to_string (Monitor_state.format_status_plain state) in
    printfn "%s: tui=%S plain=%S" label tui plain
  in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Failed;
  ignore
    (Monitor_state.apply_diagnostics
       state
       [ Add { (make_diag 1 "w1") with severity = Some Warning } ]);
  show "warning-only";
  ignore (Monitor_state.apply_diagnostics state [ Add (make_diag 2 "e1") ]);
  show "error-and-warning";
  ignore
    (Monitor_state.apply_diagnostics
       state
       [ Add { (make_diag 3 "e2") with severity = None } ]);
  show "error-none-and-warning";
  Lwd.quick_release root;
  [%expect
    {|
    warning-only: tui="Build failed, waiting for filesystem changes..." plain="Build failed, waiting for filesystem changes..."
    error-and-warning: tui="Had 1 error, waiting for filesystem changes..." plain="Had 1 error, waiting for filesystem changes..."
    error-none-and-warning: tui="Had 2 errors, waiting for filesystem changes..." plain="Had 2 errors, waiting for filesystem changes..." |}]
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
    if i mod 3 = 0
    then cache_event ~ts:i "hit" "a"
    else if i mod 3 = 1
    then cache_event ~ts:i "miss" "b"
    else
      parse_trace_event
        (trace_sexp "gc" "gc" ~ts:i [ kv "heap_words" (Int.to_string (i * 10)) ])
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
    (Option.value_map sum.last_heap ~default:"none" ~f:Bytes_unit.pp)
    (Option.value_map sum.trace_path ~default:"none" ~f:Path.External.to_string);
  Monitor_state.reset_trace state;
  let sum_after = Lwd.quick_sample sum_root in
  printfn
    "after reset: retained=%d total=%d path=%s"
    (List.length (Lwd.quick_sample evs_root))
    sum_after.total_events
    (Option.value_map sum_after.trace_path ~default:"none" ~f:Path.External.to_string);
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
    (In_progress.to_progress
       { In_progress.default with
         complete = 6
       ; remaining = 4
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
  let show = show_status state root in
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
  let events =
    List.init 105 ~f:(fun i ->
      parse_trace_event (build_start_sexp ~ts:i ~run_id:(i + 1) []))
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
  let start_ev =
    parse_trace_event
      (trace_sexp
         "process"
         "start"
         ~ts:100
         [ kv "pid" "777"
         ; kv "prog" "ocamlopt"
         ; kv_list "target_files" [ atom "foo.cmx" ]
         ])
  in
  Monitor_state.add_trace_events state [ start_ev ];
  printfn "active after start=%d" (Int.Map.cardinal (Lwd.quick_sample active_root));
  let finishes =
    List.init 30 ~f:(fun i ->
      let dur_ns = Int64.mul (Int64.of_int (i + 1)) 10_000_000L in
      parse_trace_event
        (trace_dur_sexp
           "process"
           "finish"
           ~ts:200
           ~dur_ns
           [ kv "pid" (Int.to_string (777 + i)); kv "prog" (Printf.sprintf "cmd_%d" i) ]))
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

let%expect_test "staged promote events do not mark files as promoted" =
  let state = Monitor_state.create () in
  Monitor_state.add_trace_events
    state
    [ promote_event ~ts:100 ~how:(Some "staged") "src/staged.ml"
    ; promote_event ~ts:200 ~how:(Some "direct") "src/direct.ml"
    ; promote_event ~ts:300 ~how:None "src/promoted.ml"
    ];
  let promoted = sample_lwd (Monitor_state.promoted_files state) in
  printfn "staged: %b" (String.Set.mem promoted "src/staged.ml");
  printfn "direct: %b" (String.Set.mem promoted "src/direct.ml");
  printfn "plain: %b" (String.Set.mem promoted "src/promoted.ml");
  [%expect
    {|
    staged: false
    direct: true
    plain: true |}]
;;

let%expect_test "repeated build-start with same run_id after finish starts new round" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.build_rounds state) in
  let build_start ~ts ~run_id ~restart =
    parse_trace_event
      (build_start_sexp ~ts ~run_id [ kv "restart" (Bool.to_string restart) ])
  in
  let build_finish ~ts ~run_id ~outcome =
    parse_trace_event
      (trace_sexp
         "build"
         "build-finish"
         ~ts
         [ kv "run_id" (Int.to_string run_id); kv "outcome" outcome ])
  in
  let show_rounds label =
    let rounds = Lwd.quick_sample root in
    let desc =
      List.map rounds ~f:(fun (r : Monitor_state.Build_round.t) ->
        let status =
          match r.status with
          | Running -> "running"
          | Finished f ->
            let out =
              Option.value_map
                f.stats.outcome
                ~default:"none"
                ~f:Trace_event.Build_outcome.to_string
            in
            "finished(" ^ out ^ ")"
        in
        Printf.sprintf
          "#%d:%s(restarts=%d)"
          (Trace_event.Run_id.to_int r.run_id)
          status
          r.restarts)
      |> String.concat ~sep:", "
    in
    printfn "%s: count=%d [%s]" label (List.length rounds) desc
  in
  Monitor_state.add_trace_events
    state
    [ build_start ~ts:100 ~run_id:0 ~restart:false
    ; build_finish ~ts:200 ~run_id:0 ~outcome:"success"
    ];
  show_rounds "after first build";
  Monitor_state.add_trace_events state [ build_start ~ts:300 ~run_id:0 ~restart:false ];
  show_rounds "after second start";
  Monitor_state.add_trace_events state [ build_start ~ts:350 ~run_id:0 ~restart:true ];
  show_rounds "after restart";
  Monitor_state.add_trace_events
    state
    [ build_finish ~ts:400 ~run_id:0 ~outcome:"failure" ];
  show_rounds "after second finish";
  Lwd.quick_release root;
  [%expect
    {|
    after first build: count=1 [#0:finished(success)(restarts=0)]
    after second start: count=2 [#0:running(restarts=0), #0:finished(success)(restarts=0)]
    after restart: count=2 [#0:running(restarts=1), #0:finished(success)(restarts=0)]
    after second finish: count=2 [#0:finished(failure)(restarts=1), #0:finished(success)(restarts=0)] |}]
;;

let%expect_test "server_info state deduplicates updates and clears on disconnect/reset" =
  let state = Monitor_state.create () in
  let invalidations = ref 0 in
  let root =
    Lwd.observe
      ~on_invalidate:(fun _ -> incr invalidations)
      (Monitor_state.server_info state)
  in
  let sample_info () =
    match Lwd.quick_sample root with
    | None -> "none"
    | Some info ->
      Printf.sprintf "j=%d clients=%d" info.concurrency (List.length info.clients)
  in
  printfn "initial: %s inv=%d" (sample_info ()) !invalidations;
  let info1 = sample_server_info in
  Monitor_state.set_server_info state (Some info1);
  printfn "after set1: %s inv=%d" (sample_info ()) !invalidations;
  (* Setting an equal value should not invalidate Lwd *)
  Monitor_state.set_server_info state (Some { info1 with clients = [ "monitor_cmd" ] });
  printfn "after equal set: %s inv=%d" (sample_info ()) !invalidations;
  (* Changing clients invalidates *)
  Monitor_state.set_server_info
    state
    (Some { info1 with clients = [ "monitor_cmd"; "ocamllsp" ] });
  printfn "after set2: %s inv=%d" (sample_info ()) !invalidations;
  (* Disconnect clears server_info *)
  Monitor_state.set_connection state Disconnected;
  printfn "after disconnect: %s inv=%d" (sample_info ()) !invalidations;
  (* clear_rpc_state also clears server_info *)
  Monitor_state.set_server_info state (Some info1);
  ignore (sample_info ());
  Monitor_state.clear_rpc_state state;
  printfn "after clear_rpc_state: %s" (sample_info ());
  Lwd.quick_release root;
  [%expect
    {|
    initial: none inv=0
    after set1: j=8 clients=1 inv=1
    after equal set: j=8 clients=1 inv=1
    after set2: j=8 clients=2 inv=2
    after disconnect: none inv=3
    after clear_rpc_state: none |}]
;;

let%expect_test "concurrency displays in status bar and clears on disconnect/reset" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.status_pp state) in
  let show = show_status state root in
  Monitor_state.set_connection state Connected;
  Monitor_state.set_progress state Success;
  show "none";
  Monitor_state.set_concurrency state (Some 4);
  show "j4";
  Monitor_state.set_concurrency state (Some 8);
  show "j8";
  Monitor_state.set_connection state Disconnected;
  printfn
    "after disconnect: %b"
    (Option.is_none (Monitor_state.current_concurrency state));
  Monitor_state.set_connection state Connected;
  Monitor_state.set_concurrency state (Some 2);
  Monitor_state.clear_rpc_state state;
  printfn "after clear: %b" (Option.is_none (Monitor_state.current_concurrency state));
  Lwd.quick_release root;
  [%expect
    {|
    none: tui="Success, waiting for filesystem changes..." plain="Success, waiting for filesystem changes..."
    j4: tui="Success, waiting for filesystem changes... [-j 4]" plain="Success, waiting for filesystem changes..."
    j8: tui="Success, waiting for filesystem changes... [-j 8]" plain="Success, waiting for filesystem changes..."
    after disconnect: true
    after clear: true |}]
;;

let%expect_test
    "trace events do not spuriously invalidate slowest_actions or build_rounds"
  =
  let state = Monitor_state.create () in
  let slow_inv = ref 0 in
  let slow_root =
    Lwd.observe
      ~on_invalidate:(fun _ -> incr slow_inv)
      (Monitor_state.slowest_actions state)
  in
  let rounds_inv = ref 0 in
  let rounds_root =
    Lwd.observe
      ~on_invalidate:(fun _ -> incr rounds_inv)
      (Monitor_state.build_rounds state)
  in
  ignore (Lwd.quick_sample slow_root);
  ignore (Lwd.quick_sample rounds_root);
  let process_finish ~ts ~dur_ns prog =
    parse_trace_event (trace_dur_sexp "process" "finish" ~ts ~dur_ns [ kv "prog" prog ])
  in
  let sandbox ~ts ~dur_ns op =
    parse_trace_event (trace_dur_sexp "sandbox" op ~ts ~dur_ns [])
  in
  let build_finish_no_run_id ~ts =
    parse_trace_event (trace_sexp "build" "build-finish" ~ts [ kv "outcome" "success" ])
  in
  Monitor_state.add_trace_events state [ build_finish_no_run_id ~ts:10 ];
  let rounds = Lwd.quick_sample rounds_root in
  printfn
    "empty build-finish(no run_id): rounds=%d inv=%d"
    (List.length rounds)
    !rounds_inv;
  let initial =
    List.init 25 ~f:(fun i ->
      process_finish ~ts:(100 + i) ~dur_ns:1_000_000_000L (Printf.sprintf "slow_%d" i))
  in
  Monitor_state.add_trace_events state initial;
  let slowest = Lwd.quick_sample slow_root in
  printfn "after filling 25: len=%d inv=%d" (List.length slowest) !slow_inv;
  slow_inv := 0;
  Monitor_state.add_trace_events
    state
    [ process_finish ~ts:200 ~dur_ns:1_000_000L "fast_proc" ];
  let slowest = Lwd.quick_sample slow_root in
  printfn
    "after fast process: len=%d top=%s inv=%d"
    (List.length slowest)
    (List.hd slowest).label
    !slow_inv;
  slow_inv := 0;
  Monitor_state.add_trace_events state [ sandbox ~ts:201 ~dur_ns:1_000_000L "create" ];
  let slowest = Lwd.quick_sample slow_root in
  printfn
    "after fast sandbox: len=%d top=%s inv=%d"
    (List.length slowest)
    (List.hd slowest).label
    !slow_inv;
  slow_inv := 0;
  Monitor_state.add_trace_events
    state
    [ process_finish ~ts:202 ~dur_ns:1_000_000_000L "tie_proc" ];
  let slowest = Lwd.quick_sample slow_root in
  printfn
    "after tie process: len=%d top=%s inv=%d"
    (List.length slowest)
    (List.hd slowest).label
    !slow_inv;
  slow_inv := 0;
  Monitor_state.add_trace_events
    state
    [ process_finish ~ts:203 ~dur_ns:5_000_000_000L "very_slow" ];
  let slowest = Lwd.quick_sample slow_root in
  printfn
    "after slower process: len=%d top=%s inv=%d"
    (List.length slowest)
    (List.hd slowest).label
    !slow_inv;
  Lwd.quick_release slow_root;
  Lwd.quick_release rounds_root;
  [%expect
    {|
    empty build-finish(no run_id): rounds=0 inv=0
    after filling 25: len=25 inv=1
    after fast process: len=25 top=slow_0 inv=0
    after fast sandbox: len=25 top=slow_0 inv=0
    after tie process: len=25 top=slow_0 inv=0
    after slower process: len=25 top=very_slow inv=1 |}]
;;

let%expect_test "peeked job lifecycle clears on stop, disconnect, and clear_rpc_state" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.peeked_job state) in
  let show label =
    match Lwd.quick_sample root with
    | None -> printfn "%s: none" label
    | Some { id; output = None } -> printfn "%s: id=%d loading" label (Job.Id.to_int id)
    | Some { id; output = Some { stdout; stderr; stdout_truncated; stderr_truncated } } ->
      printfn
        "%s: id=%d stdout=%S (trunc=%b) stderr=%S (trunc=%b)"
        label
        (Job.Id.to_int id)
        stdout
        stdout_truncated
        stderr
        stderr_truncated
  in
  let id1 = Job.Id.create 1 in
  let id2 = Job.Id.create 2 in
  Monitor_state.set_connection state Connected;
  Monitor_state.apply_jobs
    state
    [ Start (make_job 1 101 "job1"); Start (make_job 2 102 "job2") ];
  show "initial";
  Monitor_state.set_peeked_job state (Some id1);
  show "peeked 1";
  (* Stale output for id2 must be ignored while peeking id1 *)
  Monitor_state.set_peeked_job_output
    state
    id2
    { stdout = "wrong"; stderr = ""; stdout_truncated = false; stderr_truncated = false };
  show "after stale id2 output";
  Monitor_state.set_peeked_job_output
    state
    id1
    { stdout = "hi\n"
    ; stderr = "err\n"
    ; stdout_truncated = true
    ; stderr_truncated = false
    };
  show "after id1 output";
  (* Stopping id2 keeps id1 peeked *)
  Monitor_state.apply_jobs state [ Stop id2 ];
  show "after stop id2";
  (* Stopping id1 clears peeked job *)
  Monitor_state.apply_jobs state [ Stop id1 ];
  show "after stop id1";
  (* clear_peeked_job_if only clears matching id *)
  Monitor_state.apply_jobs state [ Start (make_job 1 101 "job1") ];
  Monitor_state.set_peeked_job state (Some id1);
  Monitor_state.clear_peeked_job_if state id2;
  show "clear_if mismatch";
  Monitor_state.clear_peeked_job_if state id1;
  show "clear_if match";
  (* Disconnect and clear_rpc_state clear peeked job *)
  Monitor_state.set_peeked_job state (Some id1);
  Monitor_state.set_connection state Disconnected;
  show "after disconnect";
  Monitor_state.set_connection state Connected;
  Monitor_state.apply_jobs state [ Start (make_job 1 101 "job1") ];
  Monitor_state.set_peeked_job state (Some id1);
  Monitor_state.clear_rpc_state state;
  show "after clear_rpc_state";
  Lwd.quick_release root;
  [%expect
    {|
    initial: none
    peeked 1: id=1 loading
    after stale id2 output: id=1 loading
    after id1 output: id=1 stdout="hi\n" (trunc=true) stderr="err\n" (trunc=false)
    after stop id2: id=1 stdout="hi\n" (trunc=true) stderr="err\n" (trunc=false)
    after stop id1: none
    clear_if mismatch: id=1 loading
    clear_if match: none
    after disconnect: none
    after clear_rpc_state: none |}]
;;

(* When an action runs dune, the events of the inner dune are copied to the trace
   of the outer dune with an added [digest] field. They currently replace the state
   of the server, see #19496. *)
let%expect_test "events of an inner dune affect the state of the server" =
  let state = Monitor_state.create () in
  let show label =
    let summary = sample_lwd (Monitor_state.trace_summary state) in
    let rounds = sample_lwd (Monitor_state.build_rounds state) in
    let promoted = sample_lwd (Monitor_state.promoted_files state) in
    let active = sample_lwd (Monitor_state.active_processes state) in
    let slowest = sample_lwd (Monitor_state.slowest_actions state) in
    let { Monitor_state.Trace_summary.version; pid; root } =
      Option.value_exn summary.server_info
    in
    printfn "%s:" label;
    printfn
      "  server: %s pid=%d %s"
      (Option.value_exn version)
      (Pid.to_int (Option.value_exn pid))
      (Option.value_exn root);
    printfn
      "  rounds: %s"
      (String.concat_map rounds ~sep:", " ~f:(fun (r : Monitor_state.Build_round.t) ->
         let status =
           match r.status with
           | Running -> "running"
           | Finished _ -> "finished"
         in
         Printf.sprintf "#%d %s" (Trace_event.Run_id.to_int r.run_id) status));
    printfn "  cache stats: %b" (Option.is_some summary.cache_stats);
    printfn "  heap: %b" (Option.is_some summary.last_heap);
    printfn "  watcher warning: %b" (Option.is_some summary.watcher_warning);
    printfn "  promoted: %d" (String.Set.cardinal promoted);
    printfn "  active processes: %d" (Int.Map.cardinal active);
    printfn "  slowest actions: %d" (List.length slowest);
    printfn "  trace events: %d" summary.total_events
  in
  let init ~ts ~version ~pid ~root fields =
    parse_trace_event
      (trace_sexp
         "config"
         "init"
         ~ts
         (kv "version" version :: kv "pid" pid :: kv "root" root :: fields))
  in
  Monitor_state.add_trace_events
    state
    [ init ~ts:100 ~version:"3.26.0" ~pid:"1" ~root:"/outer" []
    ; parse_trace_event (build_start_sexp ~ts:200 ~run_id:0 [])
    ; parse_trace_event
        (trace_sexp "process" "start" ~ts:210 [ kv "prog" "sh"; kv "pid" "10" ])
    ];
  show "before";
  let inner = [ kv "digest" "abc" ] in
  let inner_event cat name ~ts fields =
    parse_trace_event (trace_sexp cat name ~ts (fields @ inner))
  in
  Monitor_state.add_trace_events
    state
    [ init ~ts:300 ~version:"3.26.0" ~pid:"2" ~root:"/inner" inner
    ; parse_trace_event (build_start_sexp ~ts:310 ~run_id:0 inner)
    ; inner_event "cache" "miss" ~ts:320 [ kv "head" "a"; kv "reason" "not found" ]
    ; inner_event "gc" "gc" ~ts:330 [ kv "heap_words" "1024" ]
    ; inner_event "file_watcher" "queue_overflow" ~ts:340 []
    ; parse_trace_event
        (trace_dur_sexp "process" "finish" ~ts:352 ~dur_ns:5L (kv "prog" "sh" :: inner))
    ; parse_trace_event (trace_dur_sexp "sandbox" "create" ~ts:354 ~dur_ns:5L inner)
    ; parse_trace_event (build_finish_sexp ~ts:360 ~dur_ns:50L ~run_id:0 inner)
    ; parse_trace_event (build_start_sexp ~ts:370 ~run_id:1 inner)
    ; inner_event "promote" "promote" ~ts:380 [ kv "dst" "a.ml" ]
    ];
  show "after inner dune";
  [%expect
    {|
    before:
      server: 3.26.0 pid=1 /outer
      rounds: #0 running
      cache stats: false
      heap: false
      watcher warning: false
      promoted: 0
      active processes: 1
      slowest actions: 0
      trace events: 3
    after inner dune:
      server: 3.26.0 pid=2 /inner
      rounds: #1 running, #0 finished
      cache stats: true
      heap: true
      watcher warning: true
      promoted: 1
      active processes: 0
      slowest actions: 2
      trace events: 13
    |}]
;;
