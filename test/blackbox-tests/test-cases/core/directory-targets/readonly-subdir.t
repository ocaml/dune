Rebuilding or cleaning a directory target containing a read-only (0555)
subdirectory should succeed rather than failing with Permission denied.

  $ make_directory_targets_project 3.22

  $ echo 1 > src
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (deps src)
  >  (action
  >   (bash "mkdir -p out/ro; cp src out/ro/file; chmod 555 out/ro")))
  > EOF

  $ dune build out
  $ cat _build/default/out/ro/file
  1

Trigger a rebuild of the directory target:

  $ echo 2 > src
  $ dune build out
  File "dune", lines 1-5, characters 0-114:
  1 | (rule
  2 |  (targets (dir out))
  3 |  (deps src)
  4 |  (action
  5 |   (bash "mkdir -p out/ro; cp src out/ro/file; chmod 555 out/ro")))
  Error: unlink(_build/default/out/ro/file): Permission denied
  [1]

Run dune clean:

  $ dune clean
  Error: unlink(_build/default/out/ro/file): Permission denied
  [1]

Restore permissions for cram cleanup if needed:

  $ chmod -R u+w _build 2>/dev/null || true
