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

In batch mode, RPC startup failure is non-fatal, so builds without plugins still
succeed while plugin runners see no active RPC server.

  $ mkdir -p plugin_test/plugin plugin_test/use
  $ cat > plugin_test/dune-project <<'EOF'
  > (lang dune 3.26)
  > (using action-plugin 0.1)
  > (using plugin 0.1)
  > EOF
  $ cat > plugin_test/plugin/dune <<'EOF'
  > (executable
  >  (name fake_plugin))
  > (plugin
  >  (name fake)
  >  (executable ./fake_plugin.exe))
  > EOF
  $ cat > plugin_test/plugin/fake_plugin.ml <<'EOF'
  > let () =
  >   prerr_endline "fake plugin spawned";
  >   exit 1
  > EOF
  $ dune build --root plugin_test plugin/fake_plugin.exe

When RPC cannot start, action plugins currently spawn the executable against the
unbound default address instead of failing before spawning it:

  $ rm -rf plugin_test/_build/.rpc
  $ : > plugin_test/_build/.rpc
  $ cat > plugin_test/use/dune <<'EOF'
  > (rule
  >  (target out)
  >  (action (dynamic-run ../plugin/fake_plugin.exe)))
  > EOF
  $ dune build --root plugin_test use/out
  Entering directory 'plugin_test'
  File "use/dune", lines 1-3, characters 0-70:
  1 | (rule
  2 |  (target out)
  3 |  (action (dynamic-run ../plugin/fake_plugin.exe)))
  fake plugin spawned
  Leaving directory 'plugin_test'
  [1]

Rule plugins likewise spawn the executable against the unbound default address:

  $ cat > plugin_test/use/dune <<'EOF'
  > (plugin.fake)
  > EOF
  $ dune build --root plugin_test use
  Entering directory 'plugin_test'
  File "use/dune", line 1, characters 0-13:
  1 | (plugin.fake)
      ^^^^^^^^^^^^^
  Error: Rule plugin "fake" exited with code 1.
  fake plugin spawned
  Leaving directory 'plugin_test'
  [1]
