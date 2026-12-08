open Stdune
module Trace_event = Dune_monitor.Trace_event
module Trace_tailer = Dune_monitor.Trace_tailer

let atom s = Csexp.Atom s
let list xs = Csexp.List xs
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
        ; list [ atom "heap_words"; atom "1048576" ]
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
    gc/gc heap=8.0MB major=4 minor=12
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
      ~path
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
