Source edits that do not affect an in-flight action should not cancel and
restart that action in watch mode.

Helper workspace setup:

  $ make_dune_project 3.18
  $ sync_dir="$(mktemp -d)"

  $ echo v1 > input
  $ echo other-v1 > other-input
  $ echo hang > cancel-input
  $ echo fail > stale-input

  $ cat > dune <<EOF
  > (alias (name idle))
  > (rule
  >  (target out)
  >  (deps input)
  >  (action
  >   (bash "\| echo start >> '$sync_dir/rule-runs'
  >          "\| touch '$sync_dir/rule-started'
  >          "\| while [ ! -f '$sync_dir/rule-release' ]; do sleep 0.02; done
  >          "\| cat input > out
  > )))
  > (rule
  >  (target other-out)
  >  (deps other-input)
  >  (action (copy other-input other-out)))
  > (rule
  >  (alias anon)
  >  (deps input)
  >  (action
  >   (bash "\| echo start >> '$sync_dir/anon-runs'
  >          "\| touch '$sync_dir/anon-started'
  >          "\| while [ ! -f '$sync_dir/anon-release' ]; do sleep 0.02; done
  > )))
  > (rule
  >  (alias cancel-anon)
  >  (deps cancel-input)
  >  (action
  >   (bash "\| if [ \"\$(cat cancel-input)\" = hang ]; then
  >          "\|   touch '$sync_dir/cancel-started'
  >          "\|   sleep 1000
  >          "\|   exit 1
  >          "\| fi
  > )))
  > (rule
  >  (alias fail-adopted)
  >  (deps input)
  >  (action
  >   (bash "\| echo start >> '$sync_dir/fail-runs'
  >          "\| touch '$sync_dir/fail-started'
  >          "\| while [ ! -f '$sync_dir/fail-release' ]; do sleep 0.02; done
  >          "\| echo 'adopted failure message' >&2
  >          "\| exit 1
  > )))
  > (rule
  >  (alias fail-stale)
  >  (deps stale-input)
  >  (action
  >   (bash "\| if [ \"\$(cat stale-input)\" = fail ]; then
  >          "\|   touch '$sync_dir/stale-started'
  >          "\|   while [ ! -f '$sync_dir/stale-release' ]; do sleep 0.02; done
  >          "\|   echo 'STALE ERROR SHOULD NOT APPEAR' >&2
  >          "\|   exit 1
  >          "\| fi
  > )))
  > EOF

  $ start_dune @idle

1. Adding an irrelevant file while a normal rule is running:

  $ dune rpc build --wait out > .#build1 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/rule-started"
  $ touch unrelated.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/rule-release"
  $ wait "$PID"
  $ cat .#build1
  Success
  $ wc -l < "$sync_dir/rule-runs" | tr -d ' '
  2

2. Adding an irrelevant file while an anonymous action is running:

  $ dune rpc build --wait '(alias anon)' > .#build2 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/anon-started"
  $ touch unrelated2.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/anon-release"
  $ wait "$PID"
  $ cat .#build2
  Success
  $ wc -l < "$sync_dir/anon-runs" | tr -d ' '
  2

3. Modifying an unused file cached from an earlier build:

  $ build other-out
  Success
  $ rm -f "$sync_dir/rule-runs" "$sync_dir/rule-started" "$sync_dir/rule-release"
  $ echo v2 > input
  $ dune rpc build --wait out > .#build3 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/rule-started"
  $ echo other-v2 > other-input
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/rule-release"
  $ wait "$PID"
  $ cat .#build3
  Success
  $ wc -l < "$sync_dir/rule-runs" | tr -d ' '
  2

4. Modifying an anonymous action's dependency still cancels it promptly:

  $ dune rpc build --wait '(alias cancel-anon)' > .#build4 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/cancel-started"
  $ echo ok > cancel-input
  $ with_timeout dune rpc flush-file-watcher --wait
  $ wait "$PID"
  $ cat .#build4
  Success

5. A failing anonymous action adopted across a spurious edit still reports its
error without restarting:

  $ dune rpc build --wait '(alias fail-adopted)' > .#build5 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/fail-started"
  $ touch unrelated3.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/fail-release"
  $ wait "$PID"
  [1]
  $ cat .#build5
  Failure
  $ wait_for_line_with_timeout .#dune-output 'adopted failure message' 200
  $ wc -l < "$sync_dir/fail-runs" | tr -d ' '
  2

6. A failing anonymous action whose dependency changed is discarded without
reporting the stale error:

  $ dune rpc build --wait '(alias fail-stale)' > .#build6 2>&1 &
  $ PID=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/stale-started"
  $ echo ok > stale-input
  $ with_timeout dune rpc flush-file-watcher --wait
  $ touch "$sync_dir/stale-release"
  $ wait "$PID"
  $ cat .#build6
  Success
  $ grep 'STALE ERROR SHOULD NOT APPEAR' .#dune-output || true

  $ stop_dune_quiet
