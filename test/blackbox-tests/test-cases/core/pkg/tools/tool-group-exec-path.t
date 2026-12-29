`dune exec` installs a tool declared in a tool group rather than falling back to
PATH. See #16190.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from the tool group"

  $ mkdir .bin
  $ cat > .bin/foo <<EOF
  > #!/bin/sh
  > echo "hello from PATH"
  > EOF
  $ chmod +x .bin/foo
  $ export PATH=$PWD/.bin:$PATH

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (lock_dir (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune exec foo
  hello from the tool group
