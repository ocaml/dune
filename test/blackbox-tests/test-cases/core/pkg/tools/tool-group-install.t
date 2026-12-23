Installing tool groups with `dune tools install`.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_mock_dev_tool_package bar bar "hello from bar"
  $ make_mock_dev_tool_package baz baz "hello from baz"

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools foo)
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (name other)
  >  (tools bar baz)
  >  (lock_dir (repositories mock)))
  > EOF

A group is installed by name:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1

Its binaries are made available by `dune tools env`:

  $ (eval $(dune tools env) && foo)
  hello from foo

Several groups can be installed at once:

  $ dune tools install foo other
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  Solution for _build/.dev-tools.locks/other:
  - bar.0.0.1
  - baz.0.0.1

  $ (eval $(dune tools env) && bar && baz)
  hello from bar
  hello from baz

Without arguments, every declared group is installed:

  $ dune tools install
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  Solution for _build/.dev-tools.locks/other:
  - bar.0.0.1
  - baz.0.0.1

Only declared groups and builtin tools can be installed:

  $ dune tools install nosuch
  Error: "nosuch" is neither a tool group nor a builtin tool.
  Hint: Declare it with a (tool_group ...) stanza in dune-workspace.
  [1]

`dune exec` runs the binaries of the installed groups:

  $ dune exec foo
  hello from foo
  $ dune exec baz
  hello from baz

The project does not use package management. Nothing was built among the
default context's packages, and no project lock directory was created:

  $ test -e _build/_private/default/.pkg
  [1]
  $ test -e dune.lock
  [1]

A group that is not locked is not built by `dune exec`:

  $ make_mock_dev_tool_package qux qux "hello from qux"
  $ cat >> dune-workspace <<EOF
  > (tool_group
  >  (tools qux)
  >  (lock_dir (repositories mock)))
  > EOF
  $ dune exec qux
  Error: Program 'qux' not found!
  [1]

If a program of that name is in PATH, it is the one that runs, with no hint to
install the group. See #16190.

  $ mkdir path
  $ printf '#!/bin/sh\necho hello from PATH\n' > path/qux
  $ chmod +x path/qux
  $ PATH=$PWD/path:$PATH dune exec qux
  hello from PATH

Once the group is installed, its qux wins:

  $ dune tools install qux
  Solution for _build/.dev-tools.locks/qux:
  - qux.0.0.1
  $ PATH=$PWD/path:$PATH dune exec qux
  hello from qux

A binary provided by several installed groups is ambiguous:

  $ make_mock_dev_tool_package dup foo "hello from dup"
  $ cat >> dune-workspace <<EOF
  > (tool_group
  >  (tools dup)
  >  (lock_dir (repositories mock)))
  > EOF
  $ dune tools install dup
  Solution for _build/.dev-tools.locks/dup:
  - dup.0.0.1
  $ dune exec foo
  Error: Program "foo" is provided by several tool groups: foo, dup.
  [1]
