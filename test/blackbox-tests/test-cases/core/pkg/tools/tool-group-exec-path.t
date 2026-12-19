"dune exec" when a tool of a group is also in PATH.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"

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
  >  (lock_dir (repositories mock)))
  > EOF

Another foo, outside the workspace:

  $ mkdir path
  $ printf '#!/bin/sh\necho hello from PATH\n' > path/foo
  $ chmod +x path/foo

The group is not locked. The foo in PATH runs, with no hint to lock the
group. See #16190.

  $ PATH=$PWD/path:$PATH dune exec foo
  hello from PATH

Once locked, the group's foo wins:

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1


  $ PATH=$PWD/path:$PATH dune exec foo
  hello from foo
