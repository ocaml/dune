When a copied source file target is deleted (for example when its directory
becomes data-only), touching the source file should not cancel and restart an
in-flight watch build due to stale entries in source_file_copy_targets.

  $ make_dune_project 3.18
  $ sync_dir="$(mktemp -d)"
  $ mkdir sub
  $ echo v1 > sub/input
  $ echo v1 > slow-input
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (target out)
  >  (deps input)
  >  (action (copy input out)))
  > EOF
  $ cat > dune <<EOF
  > (alias (name idle))
  > (rule
  >  (target slow-out)
  >  (deps slow-input)
  >  (action
  >   (bash "\| echo start >> '$sync_dir/runs'
  >          "\| touch '$sync_dir/started'
  >          "\| while [ ! -f '$sync_dir/release' ]; do sleep 0.02; done
  >          "\| cat slow-input > slow-out
  > )))
  > EOF

  $ start_dune
  $ build sub/out
  Success
  $ test -f _build/default/sub/input

Ignore sub so _build/default/sub is deleted:

  $ cat >> dune <<'EOF'
  > (dirs :standard \ sub)
  > EOF
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build '(alias idle)'
  Success
  $ test ! -e _build/default/sub/input

Touch sub/input while slow-out is running. Because _build/default/sub/input is
still in source_file_copy_targets, watch mode cancels and restarts slow-out:

  $ dune rpc build --wait slow-out > .#build 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/started"
  $ touch sub/input
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/release"
  $ wait "$PID"
  $ cat .#build
  Success
  $ wc -l < "$sync_dir/runs" | tr -d ' '
  2

  $ stop_dune_quiet
