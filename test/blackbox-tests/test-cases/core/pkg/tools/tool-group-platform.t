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

An inheriting group should filter its tools the same way. The project already
depends on foo, so the group takes it from the context:

  $ make_named_package_project x 3.26 foo
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (name inherited)
  >  (tools foo (bar (= :os not-this-os)))
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install inherited
  Solution for _build/.dev-tools.locks/inherited:
  - foo.0.0.1
  $ dune exec foo
  hello from foo

A shared package can have an external dependency that only applies on another
platform. On this platform nothing differs, so the group reuses the context's
build of withdepext and builds only usesdep itself:

  $ mkpkg withdepext <<EOF
  > depexts: [ [ "libtest" ] {os = "not-this-os"} ]
  > EOF
  $ mkpkg usesdep <<EOF
  > depends: [ "withdepext" ]
  > EOF
  $ make_named_package_project x 3.26 withdepext
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (name depext)
  >  (tools usesdep)
  >  (inherit (context default) (shared_packages withdepext)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install depext
  Solution for _build/.dev-tools.locks/depext:
  - usesdep.0.0.1
  - withdepext.0.0.1
  $ ls _build/_private/default/.dev-tool/depext
  usesdep
