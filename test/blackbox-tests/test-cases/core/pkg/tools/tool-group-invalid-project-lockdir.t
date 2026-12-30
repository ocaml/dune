Tools with their own lock directory do not need the packages locked for the
project to be valid.

  $ mkrepo
  $ mkpkg dep < /dev/null
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_named_package_project x 3.26 dep
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (lock_dir (repositories mock))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - dep.0.0.1

  $ echo "(((" > dune.lock/dep.0.0.1.pkg
  $ dune build @pkg-install 2>&1 | grep Error
  Error: unclosed parenthesis at end of input
  [1]

  $ dune tools exec foo 2> /dev/null
  hello from foo

The same for the repositories recorded in the lock directory:

  $ cat > dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > (repositories (complete true) (used ((source unknown://example))))
  > EOF
  $ dune tools exec foo 2> /dev/null
  hello from foo
