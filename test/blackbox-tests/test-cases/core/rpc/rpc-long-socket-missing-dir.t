Connecting to a Unix socket whose path exceeds 104 bytes and whose parent
directory does not exist (non-macOS Unix only; macOS uses pthread_chdir and
already returns Unix_error(ENOENT)).

  $ make_dune_project 3.23
  $ setup_xdg_runtime_dir
  $ mkdir -p "$XDG_RUNTIME_DIR/dune/rpc"

  $ LONG_DIR="missing-$(printf '%0110d' 0)"
  $ DUNE_RPC="unix:path=$LONG_DIR/dunerpc.sock" with_timeout dune rpc ping > long-missing.out 2>&1
  [1]
  $ cat long-missing.out
  Error:
  missing-00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000:
  No such file or directory

  $ WHERE="unix:path=$LONG_DIR/dunerpc.sock"
  $ printf '((3:pid3:123)(4:root1:.)(5:where%d:%s))' "${#WHERE}" "$WHERE" \
  > > "$XDG_RUNTIME_DIR/dune/rpc/123.csexp"
  $ with_timeout dune rpc status --all > status-long-missing.out 2>&1
  [1]
  $ cat status-long-missing.out
  Error:
  missing-00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000:
  No such file or directory
  $ rm "$XDG_RUNTIME_DIR/dune/rpc/123.csexp"
