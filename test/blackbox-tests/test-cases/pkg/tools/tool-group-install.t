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
  Usage: dune tools install [--help] COMMAND …
  dune: unknown command 'foo'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]

Its binaries are made available by `dune tools env`:

  $ (eval $(dune tools env) && foo)
  foo: command not found
  [127]

Several groups can be installed at once:

  $ dune tools install foo other
  Usage: dune tools install [--help] COMMAND …
  dune: unknown command 'foo'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]

  $ (eval $(dune tools env) && bar && baz)
  bar: command not found
  [127]

Without arguments, every declared group is installed:

  $ dune tools install
  Usage: dune tools install [--help] COMMAND …
  dune: required COMMAND name is missing, must be one of 'dune-release',
        'ocaml-index', 'ocamlearlybird', 'ocamlformat', 'ocamllsp',
        'ocamlmerlin', 'odig', 'odoc', 'opam-publish' or 'utop'
  [1]

Only declared groups and builtin tools can be installed:

  $ dune tools install nosuch
  Usage: dune tools install [--help] COMMAND …
  dune: unknown command 'nosuch'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]
