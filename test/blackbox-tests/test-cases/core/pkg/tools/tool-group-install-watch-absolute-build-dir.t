Installing a tool while dune runs in watch mode with an absolute build
directory.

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

  $ export DUNE_BUILD_DIR="$PWD/_other_build"
  $ start_dune
  $ dune build
  Success

  $ dune tools install foo > /dev/null 2>&1
  $ dune tools exec foo 2> /dev/null
  hello from foo

  $ stop_dune > /dev/null
