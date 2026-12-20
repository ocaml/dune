Interrupted watch builds emit a restart event before the interrupted iteration's
build-finish event.

  $ make_dune_project 3.22

  $ cat > x <<EOF
  > original
  > EOF

  $ cat > build.sh <<'EOF'
  > if [ "$(cat "$1")" = unstable ]; then
  >   touch "$3"
  >   sleep 1000
  >   exit 1
  > else
  >   cat "$1" > "$2"
  > fi
  > EOF

Keep the synchronization marker outside the workspace so it does not enqueue its
own source invalidation.

  $ marker="$TMPDIR/go-ahead"
  $ cat > dune <<EOF
  > (rule
  >  (target y)
  >  (deps x build.sh)
  >  (action (run bash %{dep:build.sh} %{dep:x} y "$marker")))
  > EOF

  $ rm -f "$marker"
  $ start_dune @idle

  $ build y
  Success
  $ wait_for_watch_build_summary 1
  $ cat _build/default/y
  original

  $ echo unstable > x
  $ (wait_for_file_with_timeout "$marker" && echo updated > x) & HELPER_PID=$!
  $ build y
  Success
  $ wait "$HELPER_PID"
  $ wait_for_watch_build_summary 2
  $ cat _build/default/y
  updated

  $ stop_dune > /dev/null

  $ dune trace cat | jq_dune -s '
  > [ .[] | buildEvents | del(.args.process_times, .args.rusage, .args.rules, .args.memo) ]
  > | .[-5:]'
  [
    {
      "args": {
        "run_id": 2,
        "restart": true
      },
      "name": "build-start"
    },
    {
      "args": {
        "run_id": 2,
        "reasons": [
          "x changed"
        ]
      },
      "name": "build-restart"
    },
    {
      "args": {
        "run_id": 2,
        "outcome": "failure",
        "restart_duration": "number"
      },
      "name": "build-finish"
    },
    {
      "args": {
        "run_id": 3,
        "restart": true
      },
      "name": "build-start"
    },
    {
      "args": {
        "run_id": 3,
        "outcome": "success",
        "restart_duration": "number"
      },
      "name": "build-finish"
    }
  ]
