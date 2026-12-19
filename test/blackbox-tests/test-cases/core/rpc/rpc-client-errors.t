Regression tests for RPC client error reporting.

  $ make_dune_project 3.23

1. Connecting to an abandoned Unix socket (ECONNREFUSED).

  $ dune_cmd mksocket abandoned.sock
  $ DUNE_RPC=unix:path=abandoned.sock with_timeout dune rpc ping > abandoned.out 2>&1
  [1]
  $ cat abandoned.out
  Error: failed to connect to RPC server unix:path=abandoned.sock
  Connection refused.
  Hint: The RPC server listening on abandoned.sock may have exited
  unexpectedly.

2. Server disconnects during RPC client handshake (Connection_dead).

  $ dune_cmd fake-rpc-server drop drop.sock drop.ready &
  $ DROP_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear drop.ready
  $ DUNE_RPC=unix:path=drop.sock with_timeout dune rpc ping > drop.out 2>&1
  [1]
  $ wait "$DROP_PID"
  $ awk '/^Error: exception /,/^  }/' drop.out
  Error: exception Response.E
    { payload = Some [ [ "id"; [ "initialize" ] ] ]
    ; message =
        "Connection terminated. This request will never receive a response."
    ; kind = Connection_dead
    }
  $ grep -c 'I must not crash\.' drop.out
  1

3. Server returns a Code_error with an exception and backtrace payload.

  $ dune_cmd fake-rpc-server code-error err.sock err.ready &
  $ ERR_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear err.ready
  $ DUNE_RPC=unix:path=err.sock with_timeout dune rpc ping > err.out 2>&1
  [1]
  $ wait "$ERR_PID"
  $ cat err.out
  Error: Server returned error: 
  server error (error kind: Code_error)
  Payload: (((exn "Failure(\"boom\")") (backtrace "Raised at Foo.bar in file
  \"foo.ml\", line 1\nCalled from Baz.qux")))

4. A server in the RPC registry that drops the connection during handshake
crashes `dune rpc status --all`.

  $ export TMPDIR="$(mktemp -d)"
  $ setup_xdg_runtime_dir
  $ mkdir -p "$XDG_RUNTIME_DIR/dune/rpc"
  $ dune_cmd fake-rpc-server drop status-drop.sock status-drop.ready &
  $ STATUS_DROP_PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear status-drop.ready
  $ WHERE="unix:path=status-drop.sock"
  $ printf '((3:pid3:122)(4:root1:.)(5:where%d:%s))' "${#WHERE}" "$WHERE" \
  > > "$XDG_RUNTIME_DIR/dune/rpc/122.csexp"
  $ with_timeout dune rpc status --all > status-drop.out 2>&1
  [1]
  $ wait "$STATUS_DROP_PID"
  $ awk '/^Error: exception /,/^  }/' status-drop.out
  Error: exception Response.E
    { payload = Some [ [ "id"; [ "initialize" ] ] ]
    ; message =
        "Connection terminated. This request will never receive a response."
    ; kind = Connection_dead
    }
  $ grep -c 'I must not crash\.' status-drop.out
  1
  $ rm "$XDG_RUNTIME_DIR/dune/rpc/122.csexp"
