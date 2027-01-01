Demonstrate the dune clean command:

  $ make_dune_project "3.23"

First, show that we can clean per path

  $ cat >dune <<EOF
  > (rule
  >  (targets foo)
  >  (action (bash "touch foo && echo foo")))
  > (rule
  >  (targets bar)
  >  (action (bash "touch bar && echo bar")))
  > EOF

  $ function runtest() {
  > dune build ./foo ./bar | sort
  > }

  $ runtest
  foo
  bar

  $ runtest

  $ dune clean _build/default/foo

  $ runtest
  foo

We can clean the entire workspace to re-run everything:

  $ dune clean

  $ runtest
  foo
  bar

Issue #2288: `dune clean` also accepts source directories, not just paths
inside the build directory, mirroring `dune build`. The corresponding artifacts
are removed from every build context.

  $ mkdir sub
  $ echo hello > sub/src.txt
  $ cat >sub/dune <<EOF
  > (rule
  >  (targets baz)
  >  (action (bash "touch baz && echo baz")))
  > (rule
  >  (target copy)
  >  (deps src.txt)
  >  (action (copy src.txt copy)))
  > EOF

  $ dune build sub/baz sub/copy --wait-for-filesystem-clock
  baz
  $ test -e _build/default/sub/baz && echo built
  built
  $ cat _build/default/sub/copy
  hello

Cleaning the source directory removes its artifacts, leaving the rest intact:

  $ dune clean sub
  $ test -e _build/default/sub && echo present || echo removed
  removed
  $ test -e _build/default/foo && echo present || echo removed
  present

Rebuilding after cleaning re-runs rules and re-copies source files under `sub`,
while leaving `foo` cached, and then caches the rebuilt targets again:

  $ dune build ./foo sub/baz sub/copy
  baz
  $ cat _build/default/sub/copy
  hello
  $ dune build ./foo sub/baz sub/copy

Cleaning the project root cleans the whole build context:

  $ dune clean .
  $ test -e _build/default && echo present || echo removed
  removed
