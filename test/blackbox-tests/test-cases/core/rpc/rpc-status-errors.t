Regression tests for `dune rpc status` error handling.

  $ make_dune_project 3.23

1. Single-server mode with a nonexistent socket fails without printing the
connected header.

  $ DUNE_RPC=unix:path=/nonexistent dune rpc status
  Error: failed to connect to RPC server unix:path=/nonexistent
  connect(): No such file or directory
  [1]

2. Single-server mode with a server that drops the connection mid-handshake
reports a user error without printing the connected header or crashing.

  $ dune_cmd fake-rpc-server drop single-drop.sock single-drop.ready &
  $ SINGLE_DROP_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear single-drop.ready
  $ DUNE_RPC=unix:path=single-drop.sock with_timeout dune rpc status
  Error: Connection terminated. This request will never receive a response.
  [1]
  $ wait "$SINGLE_DROP_PID"

3. `dune rpc status --all` isolates a server that drops the connection
mid-handshake and still reports healthy servers alongside it.

  $ export TMPDIR="$(mktemp -d)"
  $ setup_xdg_runtime_dir
  $ start_dune
  $ dune_cmd fake-rpc-server drop all-drop.sock all-drop.ready &
  $ ALL_DROP_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear all-drop.ready
  $ WHERE="unix:path=all-drop.sock"
  $ printf '((3:pid3:122)(4:root10:bad-server)(5:where%d:%s))' "${#WHERE}" "$WHERE" \
  > > "$XDG_RUNTIME_DIR/dune/rpc/bad.csexp"
  $ with_timeout dune rpc status --all > all-drop.out 2>&1
  $ wait "$ALL_DROP_PID"
  $ rm "$XDG_RUNTIME_DIR/dune/rpc/bad.csexp"
  $ stop_dune_quiet
  $ dune_cmd subst 'pid: [0-9]+' 'pid: $PID' < all-drop.out
  root:
  $TESTCASE_ROOT
  - pid: $PID
  - clients: 1
  root:
  bad-server
  - pid: $PID
  - clients: Connection terminated. This request will never receive a response.
