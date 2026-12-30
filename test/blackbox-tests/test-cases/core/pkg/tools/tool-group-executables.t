Each tool of a tool group lists the executables it provides with
`(executables ...)`, so `dune tools exec` knows which group to lock, build and
run. The constraint, if any, may come before or after it.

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
  >  (tools (foo (executables foo-main)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (name other)
  >  (tools
  >   (bar (>= 0.0.1) (executables bar-main))
  >   (baz (executables baz-main) (>= 0.0.1)))
  >  (lock_dir (repositories mock)))
  > EOF

Before installing, `dune tools which --allow-not-installed` prints where an
executable will be, even in a group with several tools:

  $ dune tools which --allow-not-installed baz-main
  $TESTCASE_ROOT/_build/_private/default/.dev-tool/other/baz/target/bin/baz-main
  $ dune tools which baz-main
  Error: baz-main is not installed as a dev tool
  [1]

The group providing the executable is locked, built and run:

  $ dune tools exec foo-main
       Running 'foo-main'
  hello from foo

  $ DUNE_TRACE=+sat dune tools exec baz-main
       Running 'baz-main'
  hello from baz
  $ dune trace cat | jq -s '[ .[] | select(.name == "solve") ] | length'
  1

Once locked, the group is not locked again:

  $ DUNE_TRACE=+sat dune tools exec bar-main
       Running 'bar-main'
  hello from bar
  $ dune trace cat | jq -s '[ .[] | select(.name == "solve") ] | length'
  0

An executable no group provides is an error:

  $ dune tools exec qux
  Error: No tool group provides the executable "qux".
  [1]

`dune tools which` prints the path of an installed executable of any group:

  $ dune tools which foo-main
  $TESTCASE_ROOT/_build/_private/default/.dev-tool/foo/foo/target/bin/foo-main
  $ dune tools which baz-main
  $TESTCASE_ROOT/_build/_private/default/.dev-tool/other/baz/target/bin/baz-main
  $ dune tools which qux
  Error: No tool group provides the executable "qux".
  [1]
