Running a tool with `dune exec` while dune runs in watch mode.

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

  $ dune tools install foo > /dev/null 2>&1
  $ dune exec foo
  hello from foo

  $ start_dune
  $ dune build
  Success

BUG: the tool is not found:

  $ dune exec foo 2>&1 | grep -v Warning
  executable "foo" within this project. Dune will attempt to resolve the
  executable's name within your PATH only.
  Error: Program 'foo' not found!
  [1]
  $ stop_dune > /dev/null
