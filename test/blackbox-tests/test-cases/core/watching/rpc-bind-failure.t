Startup RPC bind failures should be reported immediately and terminate dune.

  $ export DUNE_TRACE=rpc

  $ make_simple_rpc_watch_project

Poison the parent of the Unix-domain RPC socket so that binding
_build/.rpc/dune fails during startup.

  $ mkdir -p _build
  $ : > _build/.rpc

  $ OUTPUT=$(mktemp)
  $ ((dune build --passive-watch-mode >"$OUTPUT" 2>&1) || (echo exit $? >>"$OUTPUT")) &
  $ DUNE_PID=$!

  $ wait_for_dune_exit_with_timeout

The important behavior is that the process exits promptly and reports the bind
failure.

  $ grep '^Error: bind(): Not a directory$' "$OUTPUT"
  Error: bind(): Not a directory

  $ grep '^exit 1$' "$OUTPUT"
  exit 1

  $ ! with_timeout_quiet dune rpc ping >/dev/null 2>&1

If RPC setup fails after binding (for example, when registering in
XDG_RUNTIME_DIR fails), eager watch mode continues without RPC and closes and
removes the bound socket:

  $ rm -f _build/.rpc
  $ : > poisoned_runtime
  $ OUTPUT=$(mktemp)
  $ XDG_RUNTIME_DIR="$PWD/poisoned_runtime" dune build --watch x >"$OUTPUT" 2>&1 &
  $ DUNE_PID=$!

  $ wait_for_file_with_timeout _build/default/x
  $ file_status _build/.rpc/dune
  _build/.rpc/dune missing

  $ kill "$DUNE_PID"
  $ wait_for_dune_exit_with_timeout || (kill -KILL "$DUNE_PID" 2>/dev/null; wait "$DUNE_PID" 2>/dev/null; false)
