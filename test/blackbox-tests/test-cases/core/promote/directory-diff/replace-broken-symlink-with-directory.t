Directory diff promotion replaces a broken symlink at the target directory path.

  $ make_directory_targets_project

  $ mkdir expected
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir actual))
  >  (action (system "mkdir -p actual/empty")))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff expected actual)))
  > EOF

  $ dune runtest
  File "dune", lines 5-7, characters 0-56:
  5 | (rule
  6 |  (alias runtest)
  7 |  (action (diff expected actual)))
  Error: Directory expected/empty should be created
  [1]

If a broken symlink appears at the destination before promotion, `dune promote`
should replace it with the directory rather than leaving the broken symlink in
place.

  $ ln -s nonexistent expected/empty
  $ dune promote
  $ test -d expected/empty && echo created
  created
