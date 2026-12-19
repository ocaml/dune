A tool group lists the executables it provides with `(executables ...)`, so
`dune tools exec` knows which group to lock, build and run.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo-main "hello from foo"
  $ make_mock_dev_tool_package bar bar-main "hello from bar"
  $ make_mock_dev_tool_package baz baz-main "hello from baz"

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
  >  (executables foo-main)
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (name other)
  >  (tools bar baz)
  >  (executables bar-main baz-main)
  >  (lock_dir (repositories mock)))
  > EOF

The group providing the executable is locked, built and run:

  $ dune tools exec foo-main
  Usage: dune tools exec [--help] COMMAND …
  dune: unknown command 'foo-main'. Must be one of 'dune-release',
        'ocaml-index', 'ocamlearlybird', 'ocamlformat', 'ocamllsp',
        'ocamlmerlin', 'odig', 'odoc', 'opam-publish' or 'utop'
  [1]

  $ dune tools exec baz-main
  Usage: dune tools exec [--help] COMMAND …
  dune: unknown command 'baz-main'. Must be one of 'dune-release',
        'ocaml-index', 'ocamlearlybird', 'ocamlformat', 'ocamllsp',
        'ocamlmerlin', 'odig', 'odoc', 'opam-publish' or 'utop'
  [1]

Once locked, the group is not locked again:

  $ dune tools exec bar-main
  Usage: dune tools exec [--help] COMMAND …
  dune: unknown command 'bar-main'. Must be one of 'dune-release',
        'ocaml-index', 'ocamlearlybird', 'ocamlformat', 'ocamllsp',
        'ocamlmerlin', 'odig', 'odoc', 'opam-publish' or 'utop'
  [1]

An executable no group provides is an error:

  $ dune tools exec qux
  Usage: dune tools exec [--help] COMMAND …
  dune: unknown command 'qux'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]
