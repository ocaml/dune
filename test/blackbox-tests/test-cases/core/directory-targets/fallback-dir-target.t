Combining `(targets (dir foo))` with `(mode fallback)` is rejected with a user
error regardless of whether the directory contains source files.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (subdir sub
  >  (rule
  >   (targets (dir foo))
  >   (mode fallback)
  >   (action
  >    (bash
  >     "\| mkdir foo
  >     "\| echo x > foo/a
  >    ))))
  > EOF

  $ dune build sub/foo
  File "dune", lines 2-9, characters 1-113:
  2 |  (rule
  3 |   (targets (dir foo))
  4 |   (mode fallback)
  5 |   (action
  6 |    (bash
  7 |     "\| mkdir foo
  8 |     "\| echo x > foo/a
  9 |    ))))
  Error: Directory targets are not supported with (mode fallback).
  [1]

  $ mkdir sub
  $ echo unrelated > sub/other.txt

  $ dune build sub/foo
  File "dune", lines 2-9, characters 1-113:
  2 |  (rule
  3 |   (targets (dir foo))
  4 |   (mode fallback)
  5 |   (action
  6 |    (bash
  7 |     "\| mkdir foo
  8 |     "\| echo x > foo/a
  9 |    ))))
  Error: Directory targets are not supported with (mode fallback).
  [1]
