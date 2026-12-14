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
  $ test "$(cat target)" = data
  $ dune_cmd stat permissions target
  644
  $ cat '.#target.dune-temp'
  stale

A read-only staging file should not block promotion either.

  $ rm target
  $ echo stale > '.#target.dune-temp'
  $ chmod 444 '.#target.dune-temp'
  $ dune build target
  $ test "$(cat target)" = data
  $ cat '.#target.dune-temp'
  stale
  $ printf '%s\n' .#*
  .#target.dune-temp
