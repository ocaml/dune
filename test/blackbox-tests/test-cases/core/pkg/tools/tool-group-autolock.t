When tools are locked: `dune tools exec` locks a tool that is not locked yet, but
not again when one of its inputs changes.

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

`dune exec` does not lock a tool, and `dune tools exec` does so without solving
other groups:

  $ dune exec foo
  Error: Program 'foo' not found!
  [1]
  $ dune tools exec foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.1
       Running 'foo'
  foo 1

An unrelated change to the repository does not install foo again:

  $ cp $(dune tools which foo) before
  $ mkpkg unrelated </dev/null
  $ dune tools exec foo
       Running 'foo'
  foo 1
  $ cmp before $(dune tools which foo)

A new version of foo is not picked up:

  $ mkfoo 2
  $ dune tools exec foo
       Running 'foo'
  foo 1

Installing the other group reports why it cannot be solved:

  $ dune tools install missing
  Error: Unable to solve dependencies for the following lock directories:
  Lock directory _build/.dev-tools.locks/missing:
  Couldn't solve the package dependency formula.
  The following packages couldn't be found: missing
  [1]
