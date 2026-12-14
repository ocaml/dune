Verify that real Dune-generated trace.csexp events parse into structured
Trace_event.kind variants (catching schema drift against src/dune_trace).

  $ cat > dune-project <<EOF
  > (lang dune 3.16)
  > EOF
  $ cat > dune <<EOF
  > (rule
  >  (target hello.txt)
  >  (action
  >   (with-stdout-to hello.txt
  >    (run echo hi))))
  > EOF
  $ dune build --trace-file trace.csexp hello.txt
  $ ./dump_trace_events.exe trace.csexp
  build_finish
  build_start
  config_exit
  config_init
  generic
  log
  process_finish
  process_start
