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

An installed tool is found:

  $ dune tools install foo > /dev/null 2>&1
  $ dune exec --no-build foo
  hello from foo
