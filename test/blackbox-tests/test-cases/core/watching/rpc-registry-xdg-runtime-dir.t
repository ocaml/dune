An empty `XDG_RUNTIME_DIR` is ignored, so watch mode falls back to
`XDG_DATA_HOME` instead of writing `./dune/rpc/<pid>.csexp` inside the
workspace.

  $ echo '(lang dune 3.23)' > dune-project
  $ XDG_RUNTIME_DIR="" start_dune
  $ test -e dune
  [1]
  $ ls "$XDG_DATA_HOME/dune/rpc" | dune_cmd subst '[0-9]+\.csexp' '$PID.csexp'
  $PID.csexp
  $ stop_dune_quiet

A relative `XDG_RUNTIME_DIR` is also ignored, so watch mode falls back to
`XDG_DATA_HOME`.

  $ XDG_RUNTIME_DIR="relative/runtime" start_dune
  $ test -e relative
  [1]
  $ ls "$XDG_DATA_HOME/dune/rpc" | dune_cmd subst '[0-9]+\.csexp' '$PID.csexp'
  $PID.csexp
  $ stop_dune_quiet
