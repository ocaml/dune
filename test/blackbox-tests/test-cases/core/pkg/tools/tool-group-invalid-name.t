A tool whose name is not a valid opam package name.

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
  >  (tools (./ocamlformat (executables bar)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF

BUG: the name is accepted. It must at least not affect the other tools:

  $ dune tools exec foo 2> /dev/null
  hello from foo
