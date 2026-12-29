Tools are locked automatically, and again when one of their inputs changes.

  $ mkrepo

Each installation of foo leaves a different timestamp in its executable:

  $ mkfoo() {
  > mkpkg foo $1 <<EOF
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/foo" ]
  >   [ "sh" "-c" "echo 'echo foo $1' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "date '+# %s%N' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/foo" ]
  > ]
  > EOF
  > }
  $ mkfoo 1

The other group cannot be solved:

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools missing)
  >  (lock_dir (repositories mock)))
  > EOF

A tool runs without having been installed, and without solving other groups:

  $ dune exec foo
  foo 1
  $ dune tools exec foo
       Running 'foo'
  foo 1

Solving again after an unrelated change to the repository finds the same
solution, so foo is not installed again:

  $ cp $(dune tools which foo) before
  $ mkpkg unrelated </dev/null
  $ dune tools exec foo
       Running 'foo'
  foo 1
  $ cmp before $(dune tools which foo)

A new version of foo is picked up:

  $ mkfoo 2
  $ dune tools exec foo
       Running 'foo'
  foo 2

Installing the other group reports why it cannot be solved:

  $ dune tools install missing
  File "dune-workspace", lines 9-11, characters 0-61:
   9 | (tool_group
  10 |  (tools missing)
  11 |  (lock_dir (repositories mock)))
  Error: Unable to lock the tool "missing":
  Couldn't solve the package dependency formula.
  The following packages couldn't be found: missing
  [1]
