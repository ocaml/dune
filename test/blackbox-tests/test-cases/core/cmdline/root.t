The interaction and order of overriding [DUNE_ROOT] and [--root].

Feature request https://github.com/ocaml/dune/issues/12399

Create a [dune-project] and [dune] at the root and in 2 subdirectories:

  $ make_dune_project 3.21
  $ cat >dune <<EOF
  > (rule
  >   (alias runtest)
  >   (action (echo "root\n")))
  > EOF

  $ mkdir subdir1
  $ cat >subdir1/dune-project <<EOF
  > (lang dune 3.21)
  > EOF
  $ cat >subdir1/dune <<EOF
  > (rule
  >   (alias runtest)
  >   (action (echo "subdir1\n")))
  > EOF

  $ mkdir subdir2
  $ cat >subdir2/dune-project <<EOF
  > (lang dune 3.21)
  > EOF
  $ cat >subdir2/dune <<EOF
  > (rule
  >   (alias runtest)
  >   (action (echo "subdir2\n")))
  > EOF

When the root is [.], specifying it is redundant:

  $ dune runtest --force
  root
  subdir1
  subdir2

  $ dune runtest --force --root=.
  root
  subdir1
  subdir2

  $ DUNE_ROOT=. dune runtest --force
  root
  subdir1
  subdir2

When the root is a different directory, honor it:

  $ dune runtest --force --root=./subdir1
  subdir1

  $ DUNE_ROOT=./subdir1 dune runtest --force
  subdir1

  $ cd subdir1 && dune runtest --force && cd ..
  subdir1

  $ cd subdir1 && dune runtest --force --root=. && cd ..
  subdir1

  $ cd subdir1 && DUNE_ROOT=. dune runtest --force && cd ..
  subdir1

  $ cd subdir1 && dune runtest --force --root=.. && cd ..
  root
  subdir1
  subdir2

  $ cd subdir1 && DUNE_ROOT=.. dune runtest --force && cd ..
  root
  subdir1
  subdir2

When both [--root] and [DUNE_ROOT] are specified, [--root] has priority:

  $ DUNE_ROOT=./subdir1 dune runtest --force --root=./subdir2
  subdir2

With --ignore-workspace, a workspace file should not determine the root.
Run outside the Dune source tree with automatic root discovery enabled.

  $ unset INSIDE_DUNE
  $ cd "$(mktemp -d)"
  $ echo '(lang dune 3.21)' > dune-workspace
  $ mkdir -p project/subdir
  $ echo '(lang dune 3.21)' > project/dune-project
  $ cd project/subdir

By default, the workspace file determines the root.

  $ dune build --no-print-directory --build-dir _build-auto
  $ test -d ../../_build-auto

With --ignore-workspace, Dune should discover the project root instead.

  $ dune build --ignore-workspace --no-print-directory --build-dir _build-ignore
  $ test -d ../_build-ignore

An explicitly specified root still takes precedence.

  $ dune build --ignore-workspace --root ../.. --no-print-directory --build-dir _build-explicit
  $ test -d ../../_build-explicit

A workspace file alone is insufficient to discover a root when ignored.

  $ cd ../..
  $ dune build --ignore-workspace 2> error.log
  [1]
  $ head -n 1 error.log
  Error: I cannot find the root of the current workspace/project.
