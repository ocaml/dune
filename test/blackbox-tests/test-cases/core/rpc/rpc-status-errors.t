Regression tests for `dune rpc status` error handling.

  $ make_dune_project 3.23

1. Single-server mode with a nonexistent socket currently prints the connected
header and exits 0.

  $ DUNE_RPC=unix:path=/nonexistent dune rpc status
  Server is listening on unix:path=/nonexistent
  Connected clients (including this one):
  Error: failed to connect to RPC server unix:path=/nonexistent
  connect(): No such file or directory

2. Single-server mode with a server that drops the connection mid-handshake
currently prints the connected header and crashes with an unhandled exception.

  $ dune_cmd fake-rpc-server drop single-drop.sock single-drop.ready &
  $ SINGLE_DROP_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear single-drop.ready
  $ DUNE_RPC=unix:path=single-drop.sock with_timeout dune rpc status > single-drop.out 2>&1
  [1]
  $ wait "$SINGLE_DROP_PID"
  $ head -n 2 single-drop.out
  Server is listening on unix:path=single-drop.sock
  Connected clients (including this one):
  $ awk '/^Error: exception /,/^  }/' single-drop.out
  Error: exception Response.E
    { payload = Some [ [ "id"; [ "initialize" ] ] ]
    ; message =
        "Connection terminated. This request will never receive a response."
    ; kind = Connection_dead
    }
  $ grep -c 'I must not crash\.' single-drop.out
  1

3. `dune rpc status --all` crashes when one registered server drops the
connection mid-handshake, failing to report a healthy server alongside it.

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
  [1]
  $ wait "$ALL_DROP_PID"
  $ rm "$XDG_RUNTIME_DIR/dune/rpc/bad.csexp"
  $ stop_dune_quiet
  $ awk '/^Error: exception /,/^  }/' all-drop.out
  Error: exception Response.E
    { payload = Some [ [ "id"; [ "initialize" ] ] ]
    ; message =
        "Connection terminated. This request will never receive a response."
    ; kind = Connection_dead
    }
  $ grep -c 'I must not crash\.' all-drop.out
  1
  $ grep -c '^root:' all-drop.out
  0
  [1]
