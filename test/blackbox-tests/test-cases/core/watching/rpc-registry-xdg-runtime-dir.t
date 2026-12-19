An empty `XDG_RUNTIME_DIR` currently causes watch mode to write its RPC
registry entry to `./dune/rpc/<pid>.csexp` inside the workspace instead of
falling back to `XDG_DATA_HOME`.

  $ echo '(lang dune 3.23)' > dune-project
  $ XDG_RUNTIME_DIR="" start_dune
  $ ls dune/rpc | dune_cmd subst '[0-9]+\.csexp' '$PID.csexp'
  $PID.csexp
  $ test -e "$XDG_DATA_HOME/dune/rpc"
  [1]
  $ stop_dune_quiet
  $ rm -rf dune

A relative `XDG_RUNTIME_DIR` currently writes its RPC registry entry under the
relative directory inside the workspace instead of falling back to
`XDG_DATA_HOME`.

  $ XDG_RUNTIME_DIR="relative/runtime" start_dune
  $ ls relative/runtime/dune/rpc | dune_cmd subst '[0-9]+\.csexp' '$PID.csexp'
  $PID.csexp
  $ test -e "$XDG_DATA_HOME/dune/rpc"
  [1]
  $ stop_dune_quiet
  $ rm -rf relative
