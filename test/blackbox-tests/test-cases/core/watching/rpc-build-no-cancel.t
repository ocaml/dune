Submitting a new RPC build while a build is already running joins the active
build without cancelling it or killing its in-flight actions.

  $ # Needed when upgrading this test to Dune language 3.25:
  $ # export DUNE_CONFIG__LANDLOCK=disabled
  $ make_dune_project 3.23
  $ export DUNE_TRACE=build,rpc

1. Passive watch mode: submitting a second RPC build while a first RPC build is
running.

  $ tmp="$(mktemp -d)"
  $ slow_started="$tmp/slow-started"
  $ slow_starts="$tmp/slow-starts"
  $ slow_cancelled="$tmp/slow-cancelled"
  $ slow_release="$tmp/slow-release"
  $ cat > dune <<EOF
  > (rule
  >  (target slow-target)
  >  (action
  >   (bash "set +e; pid='';
  >          trap ': > \"$slow_cancelled\"; [ -n \"\$pid\" ] && kill \"\$pid\" 2>/dev/null; exit 0' TERM;
  >          echo start >> '$slow_starts';
  >          : > '$slow_started';
  >          while [ ! -e '$slow_release' ]; do sleep 0.01 & pid=\$!; wait \"\$pid\"; done;
  >          echo slow > slow-target")))
  > (rule
  >  (target fast-target)
  >  (action (write-file fast-target "fast\n")))
  > EOF

  $ start_dune -j 2
  $ dune rpc build --wait slow-target > .#slow.out 2>&1 &
  $ SLOW=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$slow_started"

  $ with_timeout dune rpc build --wait fast-target
  Success
  $ cat _build/default/fast-target
  fast

  $ touch "$slow_release"
  $ wait_for_pid_to_exit_with_timeout "$SLOW" 200 || (cat .#slow.out; false)
  $ wait "$SLOW"
  $ cat .#slow.out
  Success
  $ cat _build/default/slow-target
  slow
  $ wc -l < "$slow_starts" | tr -d ' '
  1
  $ test -e "$slow_cancelled" && echo "cancelled: yes" || echo "cancelled: no"
  cancelled: no
  $ stop_dune_quiet
  $ dune trace cat | jq_dune -s '[ .[] | buildEvents | select(.name == "build-start") ] | length'
  1

2. Eager watch mode: submitting an RPC build while the eager sticky build is
running.

  $ rm -rf _build
  $ tmp2="$(mktemp -d)"
  $ eager_started="$tmp2/eager-started"
  $ eager_starts="$tmp2/eager-starts"
  $ eager_cancelled="$tmp2/eager-cancelled"
  $ eager_release="$tmp2/eager-release"
  $ cat > dune <<EOF
  > (rule
  >  (alias default)
  >  (target eager-target)
  >  (action
  >   (bash "set +e; pid='';
  >          trap ': > \"$eager_cancelled\"; [ -n \"\$pid\" ] && kill \"\$pid\" 2>/dev/null; exit 0' TERM;
  >          echo start >> '$eager_starts';
  >          : > '$eager_started';
  >          while [ ! -e '$eager_release' ]; do sleep 0.01 & pid=\$!; wait \"\$pid\"; done;
  >          echo eager > eager-target")))
  > (rule
  >  (target rpc-target)
  >  (action (write-file rpc-target "rpc\n")))
  > EOF

  $ dune build @default --watch -j 2 > .#dune-output 2>&1 &
  $ DUNE_PID=$!
  $ wait_for_rpc_server
  $ with_timeout dune_cmd wait-for-file-to-appear "$eager_started"

  $ with_timeout dune rpc build --wait rpc-target
  Success
  $ cat _build/default/rpc-target
  rpc

  $ touch "$eager_release"
  $ wait_for_build_finish
  $ stop_dune > /dev/null
  $ cat _build/default/eager-target
  eager
  $ wc -l < "$eager_starts" | tr -d ' '
  1
  $ test -e "$eager_cancelled" && echo "cancelled: yes" || echo "cancelled: no"
  cancelled: no
  $ dune trace cat | jq_dune -s '[ .[] | buildEvents | select(.name == "build-start") ] | length'
  1
