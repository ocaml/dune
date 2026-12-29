A tool that is not needed on the current platform, but is also a package shared
with the project.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_mock_dev_tool_package bar bar "hello from bar"
  $ make_named_package_project x 3.26 bar
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (lock_dir (repositories mock))
  > (tool_group
  >  (name tools)
  >  (tools
  >   (foo (executables foo))
  >   (bar (= :os not-this-os) (executables bar)))
  >  (inherit (context default) (shared_packages bar)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1

  $ dune tools exec foo 2> /dev/null
  hello from foo

The tool is not run, as it is not needed on this platform:

  $ dune tools exec bar 2>&1 | grep Error
  Error: The tool group providing "bar" did not install it.
  [1]
