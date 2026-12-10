Running `dune-monitor --display=tui` without a TTY should fail with a clean
error rather than silently exiting 0 on stdin EOF.

  $ true | dune-monitor --display=tui --quit-on-disconnect
  Error: --display=tui requires an interactive terminal.
  [1]
  $ true | dune-monitor --display=tui
  Error: --display=tui requires an interactive terminal.
  [1]
