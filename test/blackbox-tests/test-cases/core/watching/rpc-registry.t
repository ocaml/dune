Batch builds register in dune/rpc-batch rather than the watch registry
dune/rpc. Use an isolated runtime directory so registry queries do not see
watchers started by other tests.

  $ export TMPDIR="$(mktemp -d)"
  $ setup_xdg_runtime_dir
  $ export DUNE_TRACE=rpc
  $ cp "$(command -v action_plugin_helper)" ./action_plugin_helper.exe

  $ cat > dune-project <<EOF
  > (lang dune 3.23)
  > (using action-plugin 0.1)
  > EOF

  $ cat > dune <<EOF
  > (rule
  >  (target x)
  >  (action (write-file %{target} ok)))
  > 
  > (rule
  >  (target dynamic-target)
  >  (deps input)
  >  (action
  >   (progn
  >    (dynamic-run ./action_plugin_helper.exe noop)
  >    (write-file %{target} ok))))
  > EOF

An empty registry has no statuses to print.

  $ dune rpc status --all 2>&1 | dune_cmd subst '^$' '<empty>'
  <empty>
  $ dune build x

  $ dune trace cat \
  > | jq -r 'select(.cat == "rpc" and .name == "registry-write") | .args.path | sub("^.*/dune/"; "dune/") | sub("/[0-9]+\\.csexp$"; "/<PID>.csexp")'
  dune/rpc-batch/<PID>.csexp
  $ dune rpc status --all 2>&1 | dune_cmd subst '^$' '<empty>'
  <empty>

Batch builds that start the RPC server for a dynamic action also register in
dune/rpc-batch rather than dune/rpc.

  $ echo batch > input
  $ DUNE_RPC=invalid-inherited-address dune build dynamic-target

  $ dune trace cat \
  > | jq -r 'select(.cat == "rpc" and .name == "registry-write") | .args.path | sub("^.*/dune/"; "dune/") | sub("/[0-9]+\\.csexp$"; "/<PID>.csexp")'
  dune/rpc-batch/<PID>.csexp
  $ dune rpc status --all 2>&1 | dune_cmd subst '^$' '<empty>'
  <empty>

Watch mode writes a registry entry when the RPC server starts.

  $ echo watch > input
  $ start_dune

Status reports the connected client's negotiated menu. The registry view also
reports this server, rather than silently dropping it.

  $ dune rpc status 2>&1 \
  > | grep -E '^(Server|Connected|Client|- (diagnostics|status):)' \
  > | dune_cmd subst '(unix|tcp):.*' '$ENDPOINT'
  Server is listening on $ENDPOINT
  Connected clients (including this one):
  Client [status] with the following RPC versions:
  - diagnostics: 2
  - status: 1
  $ dune rpc status --all 2>&1 \
  > | dune_cmd subst 'pid: [0-9]+' 'pid: $PID'
  root:
  $TESTCASE_ROOT
  - pid: $PID
  - clients: 1

A client which has initialized but has not negotiated versions is also listed.
Wait for its initialization response rather than racing the server's accept.

  $ action_plugin_helper initialize-only "$TMPDIR/started" "$TMPDIR/release" &
  $ HELD_PID=$!
  $ wait_for_file_with_timeout "$TMPDIR/started"
  $ dune rpc status 2>&1 | grep '^Client \[held-client\]'
  Client [held-client], conducting version negotiation
  $ touch "$TMPDIR/release"
  $ wait "$HELD_PID"
  $ cp "$XDG_RUNTIME_DIR"/dune/rpc/*.csexp saved-registry

  $ build_quiet dynamic-target
  $ cat _build/default/dynamic-target
  ok

  $ stop_dune_quiet

  $ dune trace cat | jq -r 'select(.cat == "rpc" and .name == "registry-write") | .name'
  registry-write

Shutdown removes the live entry. Restoring it simulates a stale registry entry:
status must report the connection failure instead of failing the whole query.

  $ dune rpc status --all 2>&1 | dune_cmd subst '^$' '<empty>'
  <empty>
  $ cp saved-registry "$XDG_RUNTIME_DIR/dune/rpc/stale.csexp"
  $ dune rpc status --all >stale-status 2>&1
  $ grep -E '^- (pid|clients):' stale-status \
  > | dune_cmd subst 'pid: [0-9]+' 'pid: $PID'
  - pid: $PID
  - clients: failed to connect to RPC

An explicit unavailable endpoint also reports an error for a single-server
query. Do not include the transport's implementation backtrace in the output.

  $ DUNE_RPC=unix:path=missing-socket dune rpc status >failed-status 2>&1
  [1]
  $ grep '^Error: failed to connect to RPC' failed-status
  Error: failed to connect to RPC server unix:path=missing-socket

Remove the simulated stale entry before checking how explicit relative roots
are recorded in the global registry.

  $ rm "$XDG_RUNTIME_DIR/dune/rpc/stale.csexp"

Passing `--root .` records the absolute workspace root in the registry.

  $ (unset INSIDE_DUNE; dune build --root . --passive-watch-mode > .#dune-root-dot 2>&1) &
  $ DUNE_PID=$!
  $ wait_for_rpc_server
  $ dune rpc status --all 2>&1 \
  > | dune_cmd subst 'pid: [0-9]+' 'pid: $PID'
  root:
  $TESTCASE_ROOT
  - pid: $PID
  - clients: 1
  $ shutdown_dune_quiet
  $ wait_for_dune_exit

Passing `--root subproj` records the absolute workspace root in the registry.

  $ mkdir subproj
  $ cat > subproj/dune-project <<EOF
  > (lang dune 3.23)
  > EOF
  $ (unset INSIDE_DUNE; dune build --root subproj --passive-watch-mode > .#dune-root-subproj 2>&1) &
  $ DUNE_PID=$!
  $ (cd subproj && wait_for_rpc_server)
  $ dune rpc status --all 2>&1 \
  > | dune_cmd subst 'pid: [0-9]+' 'pid: $PID'
  root:
  $TESTCASE_ROOT/subproj
  - pid: $PID
  - clients: 1
  $ with_timeout_quiet dune shutdown --root subproj
  $ wait_for_dune_exit
