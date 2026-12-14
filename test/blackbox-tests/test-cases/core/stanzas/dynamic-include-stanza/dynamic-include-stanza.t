Demonstrate that we can load dynamically generated rules

  $ make_dune_project 3.14

  $ mkdir a b

  $ cat >a/dune <<EOF
  > (rule
  >  (with-stdout-to dune.inc
  >   (echo "(rule (with-stdout-to foo (echo dynamic)))")))
  > EOF

  $ dune build a/dune.inc

  $ cat >b/dune <<EOF
  > (dynamic_include ../a/dune.inc)
  > EOF

  $ dune build b/foo

At the workspace root, (dynamic_include ..) resolves to the build directory
itself, not a file.

  $ echo '(dynamic_include ..)' > dune
  $ dune build
  File "dune", line 1, characters 0-20:
  1 | (dynamic_include ..)
      ^^^^^^^^^^^^^^^^^^^^
  Error: dynamic_include expects a file, but ".." resolves to the build
  directory.
  [1]
