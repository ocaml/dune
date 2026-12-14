Promotion should leave an existing staging file untouched and create the
promoted target with mode 644, not inherit the staging file's mode.

  $ umask 022
  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (action (write-file target data)))
  > EOF
  $ echo stale > '.#target.dune-temp'
  $ chmod 600 '.#target.dune-temp'
  $ dune build target
  $ dune_cmd stat permissions target
  600
  $ cat '.#target.dune-temp' 2>/dev/null || echo missing
  missing

A read-only staging file should not block promotion either.

  $ rm target
  $ echo stale > '.#target.dune-temp'
  $ chmod 444 '.#target.dune-temp'
  $ dune build target
  File "dune", lines 1-3, characters 0-57:
  1 | (rule
  2 |  (mode promote)
  3 |  (action (write-file target data)))
  Error: .#target.dune-temp: Permission denied
  [1]
  $ cat '.#target.dune-temp' 2>/dev/null || echo missing
  missing
