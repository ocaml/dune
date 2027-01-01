Switching a `(mode promote)` rule between a file target and a directory target.

  $ make_dune_project 3.24

Start with a promoted file target:

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v1")))
  > EOF
  $ dune build foo
  $ cat foo
  v1

Switch to a promoted directory target with the same name:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir foo))
  >  (mode promote)
  >  (action
  >   (bash
  >    "\| mkdir foo
  >    "\| echo v2 > foo/a
  >   )))
  > EOF

  $ dune build foo
  $ cat foo/a
  v2

With `--ignore-promoted-rules`, Dune falls back to the promoted directory:

  $ echo edited > foo/a
  $ dune build --ignore-promoted-rules foo/a
  $ cat _build/default/foo/a
  edited
  $ dune build foo
  $ cat foo/a
  v2

Switch back to a promoted file target:

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v3")))
  > EOF

Fails with a source-directory conflict without suggesting `(mode promote)`:

  $ dune build foo
  File "dune", lines 1-4, characters 0-68:
  1 | (rule
  2 |  (target foo)
  3 |  (mode promote)
  4 |  (action (write-file foo "v3")))
  Error: This rule defines a target "foo" whose name conflicts with a source
  directory in the same directory.
  Hint: Delete "foo" from the source tree or change the rule to generate a
  different target.
  [1]

Building `@all` also reports the conflict and leaves `foo/` intact:

  $ dune build @all
  File "dune", lines 1-4, characters 0-68:
  1 | (rule
  2 |  (target foo)
  3 |  (mode promote)
  4 |  (action (write-file foo "v3")))
  Error: This rule defines a target "foo" whose name conflicts with a source
  directory in the same directory.
  Hint: Delete "foo" from the source tree or change the rule to generate a
  different target.
  [1]
  $ cat foo/a
  v2

Deleting `foo/` resolves the conflict:

  $ rm -rf foo
  $ dune build foo
  $ cat foo
  v3

Promoting a directory target into another directory does not ignore an existing
source file in the current directory:

  $ mkdir into-case
  $ cd into-case
  $ make_dune_project 3.24
  $ mkdir other
  $ echo keep > bar
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir bar))
  >  (mode (promote (into other)))
  >  (action
  >   (bash
  >    "\| mkdir bar
  >    "\| echo gen > bar/x
  >   )))
  > EOF

  $ dune build bar
  Error: Multiple rules generated for _build/default/bar:
  - file present in source tree
  - dune:1
  Hint: rm -f bar
  [1]
  $ cat bar
  keep
  $ cd ..

An in-place `(mode (promote (only ...)))` directory target colliding with an
existing file:

  $ mkdir only-case
  $ cd only-case
  $ make_dune_project 3.24
  $ echo old > baz
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir baz))
  >  (mode (promote (only *.txt)))
  >  (action
  >   (bash
  >    "\| mkdir baz
  >    "\| echo kept > baz/keep.txt
  >    "\| echo skipped > baz/skip.bin
  >   )))
  > EOF

  $ dune build baz
  $ cat baz/keep.txt
  kept
  $ cat _build/default/baz/skip.bin
  skipped
  $ test ! -e baz/skip.bin && echo not-promoted
  not-promoted
