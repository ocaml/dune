Two packages of a tool group install the same executable. Only a lists it, so
that is the one to run.

  $ mkrepo
  $ make_mock_dev_tool_package a foo "foo from a"
  $ make_mock_dev_tool_package b foo "foo from b"
  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (tool_group
  >  (name group)
  >  (tools (a (executables foo)) b)
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune tools exec foo 2> /dev/null
  foo from a

BUG: `dune exec` runs the one from b.

  $ dune exec foo
  foo from b
