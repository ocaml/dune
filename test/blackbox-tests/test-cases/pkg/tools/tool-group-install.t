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
