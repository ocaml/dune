Disconnecting a `dune fmt` RPC client while `@fmt` is running cancels its RPC
build request. Cancelling `format` must not promote unrelated files left over
in `_build/.to-promote` from an earlier build.

  $ echo '(lang dune 3.22)' > dune-project
  $ echo 'original' > other.txt
  $ markers="$(mktemp -d)"
  $ cat > dune <<EOF
  > (rule
  >  (alias check-other)
  >  (action (diff other.txt other.gen)))
  > (rule
  >  (target other.gen)
  >  (action (write-file other.gen "stale-promotion\n")))
  > (rule
  >  (alias fmt)
  >  (deps (sandbox none))
  >  (action
  >   (bash "trap \"touch '$markers/cancelled'; exit 0\" TERM;
  >          touch '$markers/ready';
  >          while true; do sleep 1; done")))
  > EOF

Register a pending promotion for `other.txt` in an earlier build:

  $ start_dune
  $ dune rpc build --wait '(alias check-other)'
  Failure
  [1]
  $ wait_for_watch_build_summary 1
  $ cat other.txt
  original

Start `dune fmt`, wait until `@fmt` is running, then disconnect the client:

  $ dune fmt > fmt.out 2>&1 &
  $ FMT=$!
  $ wait_for_file_with_timeout "$markers/ready"
  $ kill "$FMT"
  $ wait_for_pid_to_exit_with_timeout "$FMT" 200 || (cat fmt.out; false)
  $ wait "$FMT" || true
  $ wait_for_file_with_timeout "$markers/cancelled"
  $ dune rpc ping --wait
  Server appears to be responding normally

BUG: cancelling `format` on client disconnect promotes the stale `other.txt`:

  $ cat other.txt
  stale-promotion
  $ stop_dune_quiet

Shutting down the server while `dune fmt` is running also cancels the RPC build
request and must not promote stale files from an earlier build.

  $ echo 'original' > other.txt
  $ markers="$(mktemp -d)"
  $ cat > dune <<EOF
  > (rule
  >  (alias check-other)
  >  (action (diff other.txt other.gen)))
  > (rule
  >  (target other.gen)
  >  (action (write-file other.gen "stale-promotion\n")))
  > (rule
  >  (alias fmt)
  >  (deps (sandbox none))
  >  (action
  >   (bash "trap \"touch '$markers/cancelled'; exit 0\" TERM;
  >          touch '$markers/ready';
  >          while true; do sleep 1; done")))
  > EOF

  $ start_dune
  $ dune rpc build --wait '(alias check-other)'
  Failure
  [1]
  $ wait_for_watch_build_summary 1
  $ cat other.txt
  original

  $ dune fmt > fmt.out 2>&1 &
  $ FMT=$!
  $ wait_for_file_with_timeout "$markers/ready"
  $ shutdown_dune_quiet
  $ wait_for_dune_exit_with_timeout
  $ wait_for_file_with_timeout "$markers/cancelled"
  $ wait_for_pid_to_exit_with_timeout "$FMT" 200 || (cat fmt.out; false)
  $ wait "$FMT" || true

BUG: cancelling `format` on server shutdown promotes the stale `other.txt`:

  $ cat other.txt
  stale-promotion
