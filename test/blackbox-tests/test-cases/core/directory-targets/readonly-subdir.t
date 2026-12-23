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
  $ cat _build/default/out/ro/file
  2

Run dune clean:

  $ dune clean
  $ test ! -e _build && echo "cleaned"
  cleaned
