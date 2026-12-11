Running `dune-monitor --display=tui` without a TTY should fail with a clean
error rather than silently exiting 0 on stdin EOF.

  $ true | dune-monitor --display=tui --quit-on-disconnect
  $ true | dune-monitor --display=tui
