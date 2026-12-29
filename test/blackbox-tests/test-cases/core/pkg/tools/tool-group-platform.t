A tool that is not needed on the current platform is not built.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_mock_dev_tool_package bar bar "hello from bar"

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
  >  (name tools)
  >  (tools foo (bar (= :os not-this-os)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune tools install tools
  Solution for _build/.dev-tools.locks/tools:
  - foo.0.0.1
  $ (eval $(dune tools env) && foo)
  hello from foo
  $ dune exec foo
  hello from foo

It is not run either when another tool depends on it:

  $ echo 'depends: [ "bar" ]' >> $mock_packages/foo/foo.0.0.1/opam
  $ dune_cmd subst 'not-this-os\)' 'not-this-os) (executables bar)' dune-workspace
  $ dune tools exec bar
  Error: The tool group providing "bar" did not install it.
  [1]
  $ dune exec bar
  Error: Program 'bar' not found!
  [1]
