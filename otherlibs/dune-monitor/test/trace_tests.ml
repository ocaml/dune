open Stdune
open Test_helpers
module Trace_event = Dune_monitor.Trace_event
module Trace_tailer = Dune_monitor.Trace_tailer

let print_event ev = printfn "%s" (Trace_event.summary ev)

let%expect_test "parse and summarize trace events" =
  let events =
    [ list
        [ atom "process"
        ; atom "start"
        ; atom "900"
        ; list [ atom "prog"; atom "/usr/bin/ocamlc.opt" ]
        ; list [ atom "process_args"; list [ atom "-c"; atom "bar.ml" ] ]
        ]
    ; list
        [ atom "process"
        ; atom "finish"
        ; list [ atom "1000"; atom "15200000" ]
        ; list [ atom "prog"; atom "/usr/bin/ocamlopt.opt" ]
        ; list [ atom "process_args"; list [ atom "-c"; atom "foo.ml" ] ]
        ; list [ atom "exit"; atom "0" ]
        ]
    ; list
        [ atom "process"
        ; atom "finish"
        ; list [ atom "2000"; atom "500000" ]
        ; list [ atom "prog"; atom "/bin/sh" ]
        ; list [ atom "process_args"; list [ atom "-c"; atom "false" ] ]
        ; list [ atom "exit"; atom "2" ]
        ]
    ; list
        [ atom "build"
        ; atom "build-finish"
        ; list [ atom "3000"; atom "1250000000" ]
        ; list [ atom "run_id"; atom "3" ]
        ; list [ atom "outcome"; atom "success" ]
        ; list
            [ atom "rules"
            ; list
                [ list [ atom "validated"; atom "42" ]; list [ atom "failed"; atom "0" ] ]
            ]
        ]
    ; list
        [ atom "cache"
        ; atom "hit"
        ; atom "4000"
        ; list [ atom "head"; atom "_build/default/foo.cmi" ]
        ]
    ; list
        [ atom "cache"
        ; atom "miss"
        ; atom "4100"
        ; list [ atom "head"; atom "_build/default/bar.cmi" ]
        ; list [ atom "reason"; atom "not found" ]
        ]
    ; list
        [ atom "cache"
        ; atom "workspace_local_miss"
        ; atom "4200"
        ; list [ atom "target"; atom "_build/default/baz.cmi" ]
        ; list [ atom "reason"; atom "changed" ]
        ]
    ; list
        [ atom "cache"
        ; atom "fs_update"
        ; atom "4300"
        ; list [ atom "path"; atom "_build/default/baz.cmi" ]
        ]
    ; list
        [ atom "gc"
        ; atom "gc"
        ; atom "5000"
        ; list
            [ atom "heap_words"
            ; atom (Int.to_string (8 * 1024 * 1024 / (Sys.word_size / 8)))
            ]
        ; list [ atom "major_collections"; atom "4" ]
        ; list [ atom "minor_collections"; atom "12" ]
        ]
    ; list [ atom "config"; atom "exit"; atom "6000" ]
    ; list
        [ atom "config"
        ; atom "config"
        ; atom "6100"
        ; list [ atom "digest"; list [ atom "a"; atom "b" ] ]
        ; list [ atom "digest"; atom "sha256" ]
        ]
    ; list
        [ atom "process"
        ; atom "start"
        ; atom "7000"
        ; list [ atom "prog"; atom "/bin/echo" ]
        ; list [ atom "process_args"; list [ atom "line1\n\x1b[31mline2" ] ]
        ]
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
  let ev1 =
    list
      [ atom "build"; atom "build-start"; atom "100"; list [ atom "run_id"; atom "1" ] ]
  in
  let ev2 =
    list
      [ atom "cache"
      ; atom "miss"
      ; atom "200"
      ; list [ atom "head"; atom "a.out" ]
      ; list [ atom "reason"; atom "not found" ]
      ]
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
  let ev1 =
    list
      [ atom "build"
      ; atom "build-start"
      ; atom "10"
      ; list [ atom "run_id"; atom "100000" ]
      ]
  in
  let ev2 =
    list [ atom "build"; atom "build-start"; atom "20"; list [ atom "run_id"; atom "2" ] ]
  in
  let ev3 =
    list [ atom "build"; atom "build-start"; atom "30"; list [ atom "run_id"; atom "3" ] ]
  in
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
  let with_timeout p =
    Lwt.pick
      [ p
      ; Lwt.bind (Lwt_unix.sleep 5.0) (fun () ->
          Lwt.fail_with "trace tailer test timed out")
      ]
  in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () ->
       Lwt_main.run
         (with_timeout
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
  let valid1 =
    Csexp.to_string
      (list
         [ atom "build"
         ; atom "build-start"
         ; atom "100"
         ; list [ atom "run_id"; atom "7" ]
         ])
  in
  let valid2 =
    Csexp.to_string
      (list [ atom "cache"; atom "hit"; atom "200"; list [ atom "head"; atom "" ] ])
  in
  let valid3 = Csexp.to_string (list [ atom "config"; atom "exit"; atom "300" ]) in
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
  let dir = Temp.create Dir ~prefix:"dune-monitor-fifo" ~suffix:"" in
  let fifo = Filename.concat (Path.to_absolute_filename dir) "trace.fifo" in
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
  Fun.protect
    ~finally:(fun () ->
      unblock_fifo ();
      Temp.destroy Dir dir)
    (fun () ->
       Lwt_main.run
         (let open Lwt.Syntax in
          let* () = Lwt_unix.sleep 0.05 in
          Lwt.wakeup_later wake_stop ();
          let* res =
            Lwt.pick
              [ Lwt.map (fun () -> `Stopped) (Lwt.no_cancel task)
              ; Lwt.map (fun () -> `Timed_out) (Lwt_unix.sleep 0.3)
              ]
          in
          printfn
            "stopped cleanly: %b"
            (match res with
             | `Stopped -> true
             | `Timed_out -> false);
          unblock_fifo ();
          task));
  [%expect {| stopped cleanly: true |}]
;;

let%expect_test
    "trace_event parses default build-restart, file_watcher, promote, log, and rusage"
  =
  let events =
    [ list
        [ atom "build"
        ; atom "build-restart"
        ; atom "100"
        ; list [ atom "run_id"; atom "4" ]
        ; list [ atom "reasons"; list [ atom "foo.ml"; atom "bar.ml" ] ]
        ]
    ; list
        [ atom "file_watcher"
        ; atom "changed"
        ; atom "200"
        ; list [ atom "path"; atom "src/a.ml" ]
        ]
    ; list [ atom "file_watcher"; atom "queue_overflow"; atom "300" ]
    ; list
        [ atom "promote"
        ; atom "promote"
        ; atom "400"
        ; list [ atom "how"; atom "direct" ]
        ; list [ atom "src"; atom "_build/default/a.ml" ]
        ; list [ atom "dst"; atom "a.ml" ]
        ]
    ; list
        [ atom "log"; atom "warn"; atom "500"; list [ atom "message"; atom "careful" ] ]
    ; list
        [ atom "build"
        ; atom "build-start"
        ; atom "600"
        ; list [ atom "run_id"; atom "5" ]
        ; list [ atom "rusage"; list [ list [ atom "maxrss"; atom "20480" ] ] ]
        ]
    ]
  in
  List.iter events ~f:(fun sexp ->
    match Trace_event.of_sexp sexp with
    | None -> printfn "<ignored>"
    | Some ev ->
      printfn "%s" (Trace_event.summary ev);
      (match ev.kind with
       | Build_start { maxrss = Some r; _ } -> printfn "  maxrss=%d" r
       | File_watcher (Warning _) -> printfn "  warning=true"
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

let%expect_test "trace_event parses config/init, cram/cram, and pkg/fetch" =
  let events =
    [ list
        [ atom "config"
        ; atom "init"
        ; atom "100"
        ; list [ atom "version"; atom "3.22.0" ]
        ; list [ atom "pid"; atom "4321" ]
        ; list [ atom "root"; atom "/ws/project" ]
        ; list [ atom "argv"; list [ atom "dune"; atom "build"; atom "-w" ] ]
        ]
    ; list
        [ atom "cram"
        ; atom "cram"
        ; atom "200"
        ; list [ atom "test"; atom "test/my.t" ]
        ; list
            [ atom "commands"
            ; list
                [ list
                    [ list [ atom "command"; list [ atom "echo"; atom "hi" ] ]
                    ; list [ atom "real"; atom "2000000" ]
                    ]
                ; list
                    [ list [ atom "command"; list [ atom "dune"; atom "build" ] ]
                    ; list [ atom "real"; atom "850000000" ]
                    ]
                ]
            ]
        ]
    ; list
        [ atom "pkg"
        ; atom "fetch"
        ; list [ atom "300"; atom "1200000000" ]
        ; list [ atom "url"; atom "https://example.org/foo.tar.gz" ]
        ; list [ atom "target"; atom "_build/foo.tar.gz" ]
        ]
    ]
  in
  List.iter events ~f:(fun sexp ->
    match Trace_event.of_sexp sexp with
    | None -> printfn "<ignored>"
    | Some ev -> printfn "%s" (Trace_event.summary ev));
  [%expect
    {|
    config/init dune 3.22.0 pid=4321 /ws/project
    cram/cram test/my.t (2 cmds) slowest=dune build [850.0ms]
    pkg/fetch [1.20s] https://example.org/foo.tar.gz -> _build/foo.tar.gz |}]
;;

let%expect_test "trace_event parses sandbox and truncates large process stdout/stderr" =
  let big = String.make 5000 'x' in
  let proc_ev =
    Trace_event.of_sexp
      (list
         [ atom "process"
         ; atom "finish"
         ; list [ atom "100"; atom "1500000000" ]
         ; list [ atom "pid"; atom "99" ]
         ; list [ atom "prog"; atom "/usr/bin/ocamlopt" ]
         ; list [ atom "process_args"; list [ atom "-c"; atom "a.ml" ] ]
         ; list [ atom "target_files"; list [ atom "default/a.cmx" ] ]
         ; list [ atom "categories"; list [ atom "ocaml" ] ]
         ; list [ atom "stdout"; atom big ]
         ; list
             [ atom "rusage"
             ; list
                 [ list [ atom "user_cpu_time"; atom "1200000000" ]
                 ; list [ atom "system_cpu_time"; atom "100000000" ]
                 ; list [ atom "maxrss"; atom "40960" ]
                 ]
             ]
         ])
    |> Option.value_exn
  in
  let sandbox_ev =
    Trace_event.of_sexp
      (list
         [ atom "sandbox"
         ; atom "create"
         ; list [ atom "200"; atom "50000000" ]
         ; list [ atom "loc"; atom "src/dune:12" ]
         ; list [ atom "dir"; atom ".sandbox/123" ]
         ])
    |> Option.value_exn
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
      (list
         [ atom "process"
         ; atom "finish"
         ; atom "100"
         ; list [ atom "stdout"; atom big_payload ]
         ; list [ atom "stderr"; atom "))))" ]
         ; list [ atom "exit"; atom "0" ]
         ])
  in
  let follow_up =
    Csexp.to_string
      (list
         [ atom "build"
         ; atom "build-start"
         ; atom "200"
         ; list [ atom "run_id"; atom "42" ]
         ])
  in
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
  let ev =
    Csexp.to_string
      (list
         [ atom "build"
         ; atom "build-start"
         ; atom "100"
         ; list [ atom "run_id"; atom "1" ]
         ])
  in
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
         (Lwt.pick
            [ (let open Lwt.Syntax in
               let* () = done_reading in
               Lwt.wakeup_later wake_stop ();
               task)
            ; Lwt.bind (Lwt_unix.sleep 5.0) (fun () ->
                Lwt.fail_with "yield test timed out")
            ]));
  printfn "events=%d yielded_mid_file=%b" !count !sibling_ran_before_eof;
  [%expect {| events=1600 yielded_mid_file=true |}]
;;

let%expect_test "trace tailer resets immediately when trace file is deleted" =
  let path = Stdlib.Filename.temp_file "dune-monitor-delete-" ".csexp" in
  let ev1 =
    list [ atom "build"; atom "build-start"; atom "10"; list [ atom "run_id"; atom "1" ] ]
  in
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
  let wait_or_timeout secs p =
    Lwt.pick
      [ Lwt.map (fun () -> true) (Lwt.no_cancel p)
      ; Lwt.map (fun () -> false) (Lwt_unix.sleep secs)
      ]
  in
  let got_del =
    Fun.protect
      ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
      (fun () ->
         Lwt_main.run
           (let open Lwt.Syntax in
            let* ok1 = wait_or_timeout 5.0 got_first in
            if not ok1 then failwith "timed out waiting for first event";
            (* Delete file without recreating it *)
            waiting_for_delete_reset := true;
            Unix.unlink path;
            let* got_del = wait_or_timeout 1.2 got_delete_reset in
            Lwt.wakeup_later wake_stop ();
            let* () = task in
            Lwt.return got_del))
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
