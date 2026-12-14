open Stdune
open Test_helpers
module Trace_event = Dune_monitor.Trace_event
module Trace_tailer = Dune_monitor.Trace_tailer

let print_event ev = printfn "%s" (Trace_event.summary ev)

let%expect_test "parse and summarize trace events" =
  let events =
    [ trace_sexp
        "process"
        "start"
        ~ts:900
        [ kv "prog" "/usr/bin/ocamlc.opt"
        ; kv_list "process_args" [ atom "-c"; atom "bar.ml" ]
        ]
    ; trace_dur_sexp
        "process"
        "finish"
        ~ts:1000
        ~dur_ns:15_200_000L
        [ kv "prog" "/usr/bin/ocamlopt.opt"
        ; kv_list "process_args" [ atom "-c"; atom "foo.ml" ]
        ; kv "exit" "0"
        ]
    ; trace_dur_sexp
        "process"
        "finish"
        ~ts:2000
        ~dur_ns:500_000L
        [ kv "prog" "/bin/sh"
        ; kv_list "process_args" [ atom "-c"; atom "false" ]
        ; kv "exit" "2"
        ]
    ; build_finish_sexp
        ~ts:3000
        ~dur_ns:1_250_000_000L
        ~run_id:3
        [ kv "outcome" "success"
        ; kv_list "rules" [ kv "validated" "42"; kv "failed" "0" ]
        ]
    ; trace_sexp "cache" "hit" ~ts:4000 [ kv "head" "_build/default/foo.cmi" ]
    ; trace_sexp
        "cache"
        "miss"
        ~ts:4100
        [ kv "head" "_build/default/bar.cmi"; kv "reason" "not found" ]
    ; trace_sexp
        "cache"
        "workspace_local_miss"
        ~ts:4200
        [ kv "target" "_build/default/baz.cmi"; kv "reason" "changed" ]
    ; trace_sexp "cache" "fs_update" ~ts:4300 [ kv "path" "_build/default/baz.cmi" ]
    ; trace_sexp
        "gc"
        "gc"
        ~ts:5000
        [ kv "heap_words" (Int.to_string (8 * 1024 * 1024 / (Sys.word_size / 8)))
        ; kv "major_collections" "4"
        ; kv "minor_collections" "12"
        ]
    ; trace_sexp "config" "exit" ~ts:6000 []
    ; trace_sexp
        "config"
        "config"
        ~ts:6100
        [ kv_list "digest" [ atom "a"; atom "b" ]; kv "digest" "sha256" ]
    ; trace_sexp
        "process"
        "start"
        ~ts:7000
        [ kv "prog" "/bin/echo"; kv_list "process_args" [ atom "line1\n\x1b[31mline2" ] ]
    ]
  in
  List.iter events ~f:(fun sexp ->
    match Trace_event.of_sexp sexp with
    | None -> printfn "<ignored>"
    | Some ev -> print_event ev);
  [%expect
    {|
    process/start ocamlc.opt -c bar.ml
    process/finish [15.2ms] ocamlopt.opt -c foo.ml
    process/finish [500us] sh -c false (exit 2)
    build/build-finish [1.25s] run #3 success validated=42
    cache/hit hit _build/default/foo.cmi
    cache/miss miss _build/default/bar.cmi (not found)
    cache/workspace_local_miss miss _build/default/baz.cmi (changed)
    cache/fs_update path=_build/default/baz.cmi
    gc/gc heap=8.39MB major=4 minor=12
    config/exit dune exited
    config/config digest=sha256
    process/start echo line1  [31mline2 |}]
;;

let%expect_test "incremental csexp parser handles byte-by-byte chunks" =
  let ev1 = build_start_sexp ~ts:100 ~run_id:1 [] in
  let ev2 =
    trace_sexp "cache" "miss" ~ts:200 [ kv "head" "a.out"; kv "reason" "not found" ]
  in
  let payload = Csexp.to_string ev1 ^ Csexp.to_string ev2 in
  let parser = Trace_tailer.Parser.create () in
  let bytes = Bytes.of_string payload in
  let collected = ref [] in
  for i = 0 to Bytes.length bytes - 1 do
    let parsed = Trace_tailer.Parser.feed parser bytes ~pos:i ~len:1 in
    collected := !collected @ parsed
  done;
  List.iter !collected ~f:print_event;
  [%expect
    {|
    build/build-start run #1
    cache/miss miss a.out (not found) |}]
;;

let%expect_test "trace tailer tails file and resets on unlink and in-place truncation" =
  let path = Stdlib.Filename.temp_file "dune-monitor-trace-" ".csexp" in
  let write_event mode sexp =
    let oc = open_out_gen mode 0o600 path in
    output_string oc (Csexp.to_string sexp);
    close_out oc
  in
  let ev1 = build_start_sexp ~ts:10 ~run_id:100000 [] in
  let ev2 = build_start_sexp ~ts:20 ~run_id:2 [] in
  let ev3 = build_start_sexp ~ts:30 ~run_id:3 [] in
  write_event [ Open_wronly; Open_creat; Open_trunc; Open_binary ] ev1;
  let log = ref [] in
  let stop, wake_stop = Lwt.wait () in
  let got_first, wake_first = Lwt.wait () in
  let got_second, wake_second = Lwt.wait () in
  let got_third, wake_third = Lwt.wait () in
  let task =
    Trace_tailer.run
      ~path:(Path.External.of_string path)
      ~stop
      ~on_reset:(fun () -> log := "RESET" :: !log)
      ~on_events:(fun evs ->
        List.iter evs ~f:(fun ev ->
          let s = Trace_event.summary ev in
          log := s :: !log;
          if String.equal s "build/build-start run #100000" && Lwt.is_sleeping got_first
          then Lwt.wakeup_later wake_first ();
          if String.equal s "build/build-start run #2" && Lwt.is_sleeping got_second
          then Lwt.wakeup_later wake_second ();
          if String.equal s "build/build-start run #3" && Lwt.is_sleeping got_third
          then Lwt.wakeup_later wake_third ()))
  in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () ->
       Lwt_main.run
         (with_timeout
            5.0
            "trace tailer test timed out"
            (let open Lwt.Syntax in
             let* () = got_first in
             (* In-place truncation to a shorter payload *)
             write_event [ Open_wronly; Open_creat; Open_trunc; Open_binary ] ev2;
             let* () = got_second in
             (* Unlink and recreate *)
             Unix.unlink path;
             write_event [ Open_wronly; Open_creat; Open_trunc; Open_binary ] ev3;
             let* () = got_third in
             Lwt.wakeup_later wake_stop ();
             task)));
  List.iter (List.rev !log) ~f:(fun line -> printfn "%s" line);
  [%expect
    {|
    RESET
    build/build-start run #100000
    RESET
    build/build-start run #2
    RESET
    build/build-start run #3 |}]
;;

let%expect_test "parser handles adversarial inputs and random chunking identically" =
  let valid1 = Csexp.to_string (build_start_sexp ~ts:100 ~run_id:7 []) in
  let valid2 = Csexp.to_string (trace_sexp "cache" "hit" ~ts:200 [ kv "head" "" ]) in
  let valid3 = Csexp.to_string (trace_sexp "config" "exit" ~ts:300 []) in
  let stream = "))" ^ valid1 ^ "999999999999999999!" ^ valid2 ^ "0:" ^ valid3 in
  let parse_all s =
    let p = Trace_tailer.Parser.create () in
    Trace_tailer.Parser.feed p (Bytes.of_string s) ~pos:0 ~len:(String.length s)
    |> List.map ~f:Trace_event.summary
  in
  let reference = parse_all stream in
  List.iter reference ~f:(printfn "%s");
  let rng = ref 42 in
  let next_int bound =
    rng := ((!rng * 1103515245) + 12345) land 0x3fffffff;
    !rng mod bound
  in
  let all_match = ref true in
  for _ = 1 to 25 do
    let p = Trace_tailer.Parser.create () in
    let acc = ref [] in
    let i = ref 0 in
    let n = String.length stream in
    while !i < n do
      let chunk_len = min (n - !i) (next_int 9) in
      let pad = 1 + next_int 4 in
      let buf = Bytes.make (pad + chunk_len + 2) 'X' in
      Bytes.blit_string ~src:stream ~src_pos:!i ~dst:buf ~dst_pos:pad ~len:chunk_len;
      let evs = Trace_tailer.Parser.feed p buf ~pos:pad ~len:chunk_len in
      acc := !acc @ List.map evs ~f:Trace_event.summary;
      i := !i + chunk_len
    done;
    if not (List.equal String.equal !acc reference) then all_match := false
  done;
  printfn "all 25 random chunk splits match: %b" !all_match;
  [%expect
    {|
    build/build-start run #7
    cache/hit hit
    config/exit dune exited
    all 25 random chunk splits match: true |}]
;;

let%expect_test "trace tailer does not block on FIFO" =
  with_temp_dir ~prefix:"dune-monitor-fifo" (fun dir ->
    let fifo = Filename.concat dir "trace.fifo" in
    Unix.mkfifo fifo 0o600;
    let stop, wake_stop = Lwt.wait () in
    let task =
      Trace_tailer.run
        ~path:(Path.External.of_string fifo)
        ~stop
        ~on_reset:(fun () -> ())
        ~on_events:(fun _ -> ())
    in
    let unblock_fifo () =
      try
        let fd = Unix.openfile fifo [ Unix.O_WRONLY; Unix.O_NONBLOCK ] 0 in
        Unix.close fd
      with
      | Unix.Unix_error _ -> ()
    in
    Fun.protect ~finally:unblock_fifo (fun () ->
      Lwt_main.run
        (let open Lwt.Syntax in
         let* () = Lwt_unix.sleep 0.05 in
         Lwt.wakeup_later wake_stop ();
         let* res = wait_or_timeout 0.3 task in
         printfn "stopped cleanly: %b" (Option.is_some res);
         unblock_fifo ();
         task)));
  [%expect {| stopped cleanly: true |}]
;;

let%expect_test
    "trace_event parses default build-restart, file_watcher, promote, log, and rusage"
  =
  let events =
    [ trace_sexp
        "build"
        "build-restart"
        ~ts:100
        [ kv "run_id" "4"; kv_list "reasons" [ atom "foo.ml"; atom "bar.ml" ] ]
    ; trace_sexp "file_watcher" "changed" ~ts:200 [ kv "path" "src/a.ml" ]
    ; trace_sexp "file_watcher" "queue_overflow" ~ts:300 []
    ; trace_sexp
        "promote"
        "promote"
        ~ts:400
        [ kv "how" "direct"; kv "src" "_build/default/a.ml"; kv "dst" "a.ml" ]
    ; trace_sexp "log" "warn" ~ts:500 [ kv "message" "careful" ]
    ; build_start_sexp ~ts:600 ~run_id:5 [ kv_list "rusage" [ kv "maxrss" "20480" ] ]
    ]
  in
  List.iter events ~f:(fun sexp ->
    match Trace_event.of_sexp sexp with
    | None -> printfn "<ignored>"
    | Some ev ->
      printfn "%s" (Trace_event.summary ev);
      (match ev.kind with
       | Build_start { maxrss = Some r; _ } -> printfn "  maxrss=%d" r
       | File_watcher_warning _ -> printfn "  warning=true"
       | _ -> ()));
  [%expect
    {|
    build/build-restart run #4 foo.ml, bar.ml
    file_watcher/changed changed src/a.ml
    file_watcher/queue_overflow WARNING: queue_overflow
      warning=true
    promote/promote direct _build/default/a.ml -> a.ml
    log/warn careful
    build/build-start run #5
      maxrss=20480 |}]
;;

let%expect_test "trace_event parses config/init and falls back to generic for cram/pkg" =
  let events =
    [ trace_sexp
        "config"
        "init"
        ~ts:100
        [ kv "version" "3.22.0"
        ; kv "pid" "4321"
        ; kv "root" "/ws/project"
        ; kv_list "argv" [ atom "dune"; atom "build"; atom "-w" ]
        ]
    ; trace_sexp
        "cram"
        "cram"
        ~ts:200
        [ kv "test" "test/my.t"
        ; kv_list
            "commands"
            [ list [ kv_list "command" [ atom "echo"; atom "hi" ]; kv "real" "2000000" ]
            ; list
                [ kv_list "command" [ atom "dune"; atom "build" ]; kv "real" "850000000" ]
            ]
        ]
    ; trace_dur_sexp
        "pkg"
        "fetch"
        ~ts:300
        ~dur_ns:1_200_000_000L
        [ kv "url" "https://example.org/foo.tar.gz"; kv "target" "_build/foo.tar.gz" ]
    ]
  in
  List.iter events ~f:(fun sexp ->
    match Trace_event.of_sexp sexp with
    | None -> printfn "<ignored>"
    | Some ev -> printfn "%s" (Trace_event.summary ev));
  [%expect
    {|
    config/init dune 3.22.0 pid=4321 /ws/project
    cram/cram test=test/my.t
    pkg/fetch [1.20s] url=https://example.org/foo.tar.gz target=_build/foo.tar.gz |}]
;;

let%expect_test "trace_event parses sandbox and truncates large process stdout/stderr" =
  let big = String.make 5000 'x' in
  let proc_ev =
    parse_trace_event
      (trace_dur_sexp
         "process"
         "finish"
         ~ts:100
         ~dur_ns:1_500_000_000L
         [ kv "pid" "99"
         ; kv "prog" "/usr/bin/ocamlopt"
         ; kv_list "process_args" [ atom "-c"; atom "a.ml" ]
         ; kv_list "target_files" [ atom "default/a.cmx" ]
         ; kv_list "categories" [ atom "ocaml" ]
         ; kv "stdout" big
         ; kv_list
             "rusage"
             [ kv "user_cpu_time" "1200000000"
             ; kv "system_cpu_time" "100000000"
             ; kv "maxrss" "40960"
             ]
         ])
  in
  let sandbox_ev =
    parse_trace_event
      (trace_dur_sexp
         "sandbox"
         "create"
         ~ts:200
         ~dur_ns:50_000_000L
         [ kv "loc" "src/dune:12"; kv "dir" ".sandbox/123" ])
  in
  (match proc_ev.kind with
   | Process_finish { stdout = Some s; target_files; user_cpu; maxrss; _ } ->
     printfn
       "stdout capped<=2100: %b truncated=%b targets=%s cpu=%b rss=%b"
       (String.length s <= 2100)
       (String.ends_with ~suffix:"(truncated)" s)
       (String.concat ~sep:"," target_files)
       (Option.is_some user_cpu)
       (Option.is_some maxrss)
   | _ -> printfn "unexpected");
  printfn "sandbox: %s" (Trace_event.summary sandbox_ev);
  [%expect
    {|
    stdout capped<=2100: true truncated=true targets=default/a.cmx cpu=true rss=true
    sandbox: sandbox/create [50.0ms] create src/dune:12 .sandbox/123 |}]
;;

let%expect_test "parser recovers cleanly after oversized atom containing open parens" =
  let big_len = (16 * 1024 * 1024) + 1 in
  let big_payload = String.make (big_len - 3) ')' ^ "(((" in
  let oversized_sexp =
    Csexp.to_string
      (trace_sexp
         "process"
         "finish"
         ~ts:100
         [ kv "stdout" big_payload; kv "stderr" "))))"; kv "exit" "0" ])
  in
  let follow_up = Csexp.to_string (build_start_sexp ~ts:200 ~run_id:42 []) in
  let parser = Trace_tailer.Parser.create () in
  let collected = ref [] in
  let feed_chunked s =
    let bytes = Bytes.unsafe_of_string s in
    let total = String.length s in
    let pos = ref 0 in
    while !pos < total do
      let len = min 16384 (total - !pos) in
      let evs = Trace_tailer.Parser.feed parser bytes ~pos:!pos ~len in
      collected := !collected @ evs;
      pos := !pos + len
    done
  in
  feed_chunked oversized_sexp;
  feed_chunked follow_up;
  (match !collected with
   | [] -> printfn "<none>"
   | evs -> List.iter evs ~f:print_event);
  [%expect {| build/build-start run #42 |}]
;;

let%expect_test "trace tailer yields to Lwt event loop while reading multi-chunk file" =
  let path = Stdlib.Filename.temp_file "dune-monitor-yield-" ".csexp" in
  let ev = Csexp.to_string (build_start_sexp ~ts:100 ~run_id:1 []) in
  let copies = 1600 in
  let oc = open_out_bin path in
  for _ = 1 to copies do
    output_string oc ev
  done;
  close_out oc;
  let stop, wake_stop = Lwt.wait () in
  let done_reading, wake_done = Lwt.wait () in
  let count = ref 0 in
  let sibling_spawned = ref false in
  let sibling_ran = ref false in
  let sibling_ran_before_eof = ref false in
  let task =
    Trace_tailer.run
      ~path:(Path.External.of_string path)
      ~stop
      ~on_reset:(fun () -> ())
      ~on_events:(fun evs ->
        if !sibling_ran then sibling_ran_before_eof := true;
        if not !sibling_spawned
        then (
          sibling_spawned := true;
          Lwt.async (fun () ->
            let open Lwt.Syntax in
            let* () = Lwt.pause () in
            sibling_ran := true;
            Lwt.return_unit));
        count := !count + List.length evs;
        if !count >= copies && Lwt.is_sleeping done_reading
        then Lwt.wakeup_later wake_done ())
  in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () ->
       Lwt_main.run
         (with_timeout
            5.0
            "yield test timed out"
            (let open Lwt.Syntax in
             let* () = done_reading in
             Lwt.wakeup_later wake_stop ();
             task)));
  printfn "events=%d yielded_mid_file=%b" !count !sibling_ran_before_eof;
  [%expect {| events=1600 yielded_mid_file=true |}]
;;

let%expect_test "trace tailer resets immediately when trace file is deleted" =
  let path = Stdlib.Filename.temp_file "dune-monitor-delete-" ".csexp" in
  let ev1 = build_start_sexp ~ts:10 ~run_id:1 [] in
  let oc = open_out_bin path in
  output_string oc (Csexp.to_string ev1);
  close_out oc;
  let log = ref [] in
  let stop, wake_stop = Lwt.wait () in
  let got_first, wake_first = Lwt.wait () in
  let got_delete_reset, wake_delete_reset = Lwt.wait () in
  let waiting_for_delete_reset = ref false in
  let task =
    Trace_tailer.run
      ~path:(Path.External.of_string path)
      ~stop
      ~on_reset:(fun () ->
        log := "RESET" :: !log;
        if !waiting_for_delete_reset && Lwt.is_sleeping got_delete_reset
        then Lwt.wakeup_later wake_delete_reset ())
      ~on_events:(fun evs ->
        List.iter evs ~f:(fun ev ->
          let s = Trace_event.summary ev in
          log := s :: !log;
          if String.equal s "build/build-start run #1" && Lwt.is_sleeping got_first
          then Lwt.wakeup_later wake_first ()))
  in
  let got_del =
    Fun.protect
      ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
      (fun () ->
         Lwt_main.run
           (let open Lwt.Syntax in
            let* ok1 = wait_or_timeout 5.0 got_first in
            if Option.is_none ok1 then failwith "timed out waiting for first event";
            (* Delete file without recreating it *)
            waiting_for_delete_reset := true;
            Unix.unlink path;
            let* got_del = wait_or_timeout 1.2 got_delete_reset in
            Lwt.wakeup_later wake_stop ();
            let* () = task in
            Lwt.return (Option.is_some got_del)))
  in
  printfn "reset_on_delete=%b" got_del;
  List.iter (List.rev !log) ~f:(printfn "%s");
  [%expect
    {|
    reset_on_delete=true
    RESET
    build/build-start run #1
    RESET |}]
;;

let%expect_test "trace tailer handles Unix errors such as ENAMETOOLONG without crashing" =
  let long_name = "/" ^ String.make 1024 'a' in
  let stop, wake_stop = Lwt.wait () in
  let crashed =
    Lwt_main.run
      (Lwt.catch
         (fun () ->
            let open Lwt.Syntax in
            let task =
              Trace_tailer.run
                ~path:(Path.External.of_string long_name)
                ~stop
                ~on_reset:(fun () -> ())
                ~on_events:(fun _ -> ())
            in
            let* () = Lwt_unix.sleep 0.05 in
            Lwt.wakeup_later wake_stop ();
            let* () = task in
            Lwt.return_false)
         (function
           | Unix.Unix_error (ENAMETOOLONG, _, _) -> Lwt.return_true
           | exn -> Lwt.fail exn))
  in
  printfn "crashed_on_enametoolong=%b" crashed;
  [%expect {| crashed_on_enametoolong=false |}]
;;
