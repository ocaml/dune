open Stdune
open Test_helpers
module Drawing = Dune_monitor.Drawing
module Monitor_state = Dune_monitor.Monitor_state
module Trace_event = Dune_monitor.Trace_event
module Diagnostic = Dune_rpc.Private.Diagnostic
module Job = Dune_rpc.Private.Job
module Progress = Dune_rpc.Private.Progress

let pp_to_string pp = Drawing.pp_to_plain_string ~margin:max_int (Pp.hbox pp)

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
        list
          [ atom "cache"
          ; atom "hit"
          ; atom (Int.to_string i)
          ; list [ atom "head"; atom "a" ]
          ]
      else if i mod 3 = 1
      then
        list
          [ atom "cache"
          ; atom "miss"
          ; atom (Int.to_string i)
          ; list [ atom "head"; atom "b" ]
          ]
      else
        list
          [ atom "gc"
          ; atom "gc"
          ; atom (Int.to_string i)
          ; list [ atom "heap_words"; atom (Int.to_string (i * 10)) ]
          ]
    in
    parse_trace_event sexp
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
  let events =
    List.init 105 ~f:(fun i ->
      parse_trace_event
        (list
           [ atom "build"
           ; atom "build-start"
           ; atom (Int.to_string i)
           ; list [ atom "run_id"; atom (Int.to_string (i + 1)) ]
           ]))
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

let%expect_test "staged promote events do not mark files as promoted" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.promoted_files state) in
  let atom s = Csexp.Atom s in
  let list xs = Csexp.List xs in
  let promote_ev ~ts ~how dst =
    let fields =
      [ list [ atom "src"; atom ("_build/default/" ^ dst) ]
      ; list [ atom "dst"; atom dst ]
      ]
      @
      match how with
      | None -> []
      | Some h -> [ list [ atom "how"; atom h ] ]
    in
    Trace_event.of_sexp
      (list (atom "promote" :: atom "promote" :: atom (Int.to_string ts) :: fields))
    |> Option.value_exn
  in
  Monitor_state.add_trace_events
    state
    [ promote_ev ~ts:100 ~how:(Some "staged") "src/staged.ml"
    ; promote_ev ~ts:200 ~how:(Some "direct") "src/direct.ml"
    ; promote_ev ~ts:300 ~how:None "src/promoted.ml"
    ];
  let promoted = Lwd.quick_sample root in
  printfn "staged: %b" (String.Set.mem promoted "src/staged.ml");
  printfn "direct: %b" (String.Set.mem promoted "src/direct.ml");
  printfn "plain: %b" (String.Set.mem promoted "src/promoted.ml");
  Lwd.quick_release root;
  [%expect
    {|
    staged: false
    direct: true
    plain: true |}]
;;

let%expect_test "repeated build-start with same run_id after finish starts new round" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.build_rounds state) in
  let atom s = Csexp.Atom s in
  let list xs = Csexp.List xs in
  let build_start ~ts ~run_id ~restart =
    Trace_event.of_sexp
      (list
         [ atom "build"
         ; atom "build-start"
         ; atom (Int.to_string ts)
         ; list [ atom "run_id"; atom (Int.to_string run_id) ]
         ; list [ atom "restart"; atom (Bool.to_string restart) ]
         ])
    |> Option.value_exn
  in
  let build_finish ~ts ~run_id ~outcome =
    Trace_event.of_sexp
      (list
         [ atom "build"
         ; atom "build-finish"
         ; atom (Int.to_string ts)
         ; list [ atom "run_id"; atom (Int.to_string run_id) ]
         ; list [ atom "outcome"; atom outcome ]
         ])
    |> Option.value_exn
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
              Option.map f.stats.outcome ~f:Trace_event.Build_outcome.to_string
              |> Option.value ~default:"none"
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

let%expect_test "recorded trigger paths retain observed associations, not reasons" =
  let state = Monitor_state.create () in
  let root = Lwd.observe (Monitor_state.build_rounds state) in
  let field name value = list [ atom name; atom value ] in
  let event category name fields =
    parse_trace_event (list (atom category :: atom name :: atom "100" :: fields))
  in
  let changed path = event "file_watcher" "changed" [ field "path" path ] in
  let build name run = event "build" name [ field "run_id" run ] in
  let show label =
    printfn "%s:" label;
    List.iter (Lwd.quick_sample root) ~f:(fun (r : Monitor_state.Build_round.t) ->
      printfn
        "#%d paths=[%s] reasons=[%s]"
        (Trace_event.Run_id.to_int r.run_id)
        (String.concat ~sep:"," r.triggers)
        (String.concat ~sep:"," r.reasons))
  in
  Monitor_state.add_trace_events
    state
    [ build "build-start" "1"
    ; changed "src/first.ml"
    ; changed "src/second.ml"
    ; changed "src/first.ml"
    ; event
        "build"
        "build-restart"
        [ field "run_id" "1"
        ; list [ atom "reasons"; list [ atom "src/second.ml changed" ] ]
        ]
    ; build "build-finish" "1"
    ; event "build" "build-start" []
    ];
  show "matching finish leaves paths pending";
  Monitor_state.add_trace_events state [ build "build-start" "2" ];
  show "next start consumes paths";
  Monitor_state.add_trace_events
    state
    [ changed "src/third.ml"
    ; build "build-start" "2"
    ; build "build-finish" "2"
    ; changed "src/fourth.ml"
    ; build "build-start" "2"
    ];
  show "running merge versus finished reused ID";
  Monitor_state.reset_trace state;
  let paths = List.init 11 ~f:(fun i -> changed (Printf.sprintf "p%02d" i)) in
  Monitor_state.add_trace_events
    state
    (paths @ [ changed "p00"; build "build-finish" "3" ]);
  show "unmatched finish consumes first ten distinct paths";
  Monitor_state.add_trace_events state [ changed "discarded.ml" ];
  Monitor_state.reset_trace state;
  Monitor_state.add_trace_events
    state
    [ event
        "file_watcher"
        "debounce-extend"
        [ list
            [ atom "files"
            ; list [ list [ field "path" "nested.ml"; field "kind" "changed" ] ]
            ]
        ; field "invalidation_empty" "false"
        ]
    ; event "file_watcher" "queue_overflow" []
    ; event "file_watcher" "sync" [ field "id" "1"; field "retries" "0" ]
    ; build "build-start" "4"
    ; event
        "build"
        "build-restart"
        [ list [ atom "reasons"; list [ atom "file watcher queue overflow" ] ] ]
    ];
  show "reset, nested paths and pathless reasons";
  Lwd.quick_release root;
  [%expect
    {|
    matching finish leaves paths pending:
    #1 paths=[] reasons=[src/second.ml changed]
    next start consumes paths:
    #2 paths=[src/first.ml,src/second.ml] reasons=[]
    #1 paths=[] reasons=[src/second.ml changed]
    running merge versus finished reused ID:
    #2 paths=[src/fourth.ml] reasons=[]
    #2 paths=[src/first.ml,src/second.ml,src/third.ml] reasons=[]
    #1 paths=[] reasons=[src/second.ml changed]
    unmatched finish consumes first ten distinct paths:
    #3 paths=[p00,p01,p02,p03,p04,p05,p06,p07,p08,p09] reasons=[]
    reset, nested paths and pathless reasons:
    #4 paths=[] reasons=[file watcher queue overflow] |}]
;;

let%expect_test "server_info state deduplicates updates and clears on disconnect/reset" =
  let module Server_info = Dune_rpc.Private.Server_info in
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
  let info1 : Server_info.t =
    { watch_mode = `Eager
    ; concurrency = 8
    ; auto_promote = false
    ; stop_on_first_error = false
    ; contexts = [ { name = "default"; profile = "dev" } ]
    ; clients = [ "monitor_cmd" ]
    }
  in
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
  let show label =
    let tui = pp_to_string (Lwd.quick_sample root) in
    let plain = pp_to_string (Monitor_state.format_status_plain state) in
    printfn "%s: tui=%S plain=%S" label tui plain
  in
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
