Running a tool with `dune tools exec` while dune runs in watch mode. The tool is
not installed beforehand.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ start_dune
  $ dune build
  Success
  $ dune tools exec foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
       Running 'foo'
  hello from foo
  $ stop_dune > /dev/null
