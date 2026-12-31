`dune exec --no-build` does not lock or build tools.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune exec --no-build foo
  Error: Program 'foo' not found!
  [1]

The same with its path, and `dune describe location` does not install it either:

  $ foo=$(dune tools which --allow-not-installed foo)
  $ dune exec --no-build "$foo" 2> /dev/null
  [1]
  $ dune describe location foo 2>&1 | grep -o "not found"
  not found
  [1]
  $ test -e "$foo"
  [1]

An installed tool is found:

  $ dune tools install foo > /dev/null 2>&1
  $ dune exec --no-build foo
  hello from foo

  $ dune exec --no-build "$foo"
  hello from foo
  $ dune describe location foo
  _build/_private/default/.dev-tool/foo/foo/target/bin/foo
