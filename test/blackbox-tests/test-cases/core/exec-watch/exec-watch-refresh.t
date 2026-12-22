Each run of dune exec --watch should expand arguments and read the environment
again, even when the previous process exited with a nonzero status.

Replace inputs atomically so the watcher never sees a truncated file.

  $ replace_file () {
  >   printf %s "$2" > ".#$1" && mv ".#$1" "$1"
  > }
  $ make_dune_project 3.21
  $ replace_file dune '(env (_ (env-vars (MARKER first))))'
  $ replace_file arg one
  $ dune exec -w -- /bin/sh -c 'echo "observed=$MARKER:${1##*/}"; exit 7' \
  >   sh '%{read:arg}' > .#dune-output 2>&1 &
  $ DUNE_PID=$!
  $ trap 'kill "$DUNE_PID" 2>/dev/null || :' EXIT
  $ wait_for_watch_build_summary 1

Change only the argument, then only the environment:

  $ replace_file arg two
  $ wait_for_watch_build_summary 2
  $ replace_file dune '(env (_ (env-vars (MARKER second))))'
  $ wait_for_watch_build_summary 3

A failed expansion should prevent the launch but not the next restart:

  $ rm arg
  $ wait_for_watch_build_summary 4
  $ replace_file arg three
  $ wait_for_watch_build_summary 5
  $ stop_dune_quiet
  $ trap - EXIT

  $ grep -E 'observed=|Program exited|waiting for filesystem changes' .#dune-output
  observed=first:one
  Program exited with code [7]
  Success, waiting for filesystem changes...
  observed=first:two
  Program exited with code [7]
  Success, waiting for filesystem changes...
  observed=second:two
  Program exited with code [7]
  Success, waiting for filesystem changes...
  Had 1 error, waiting for filesystem changes...
  observed=second:three
  Program exited with code [7]
  Success, waiting for filesystem changes...
