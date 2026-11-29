Feeds an action's stdin from a file with `with-stdin-from`.

  $ make_dune_project 2.0

  $ cat > dune << EOF
  > (rule (with-stdin-from input (with-stdout-to output (run cat))))
  > EOF

  $ echo "Hello, Dune!" > input

  $ dune build --root . @all
  $ cat _build/default/output
  Hello, Dune!

A missing input file fails even when the action does not read from stdin.

  $ make_dune_project 3.26
  $ cat >> dune << EOF
  > (rule
  >  (alias missing-stdin)
  >  (action (no-infer (with-stdin-from missing (progn)))))
  > EOF

  $ dune build --root . @missing-stdin 2>&1 | censor
  Error:
  open(_build/.sandbox/$DIGEST/default/missing): No such file or directory
  -> required by alias missing-stdin in dune:2
  [1]
