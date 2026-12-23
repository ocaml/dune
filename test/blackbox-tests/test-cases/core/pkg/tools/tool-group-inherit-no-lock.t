A tool group that inherits a context with no lock directory.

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
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools foo)
  >  (inherit (context default)))
  > EOF

The project does not use package management. Installing the group says so:

  $ dune tools install foo
  File "dune-workspace", lines 8-10, characters 0-54:
   8 | (tool_group
   9 |  (tools foo)
  10 |  (inherit (context default)))
  Error: Tool group "foo" inherits context "default", which does not use
  package management
  Hint: Run 'dune pkg lock', or add (pkg enabled) to dune-workspace
  [1]

The group is not locked, so foo is looked up in PATH:

  $ dune exec foo
  Error: Program 'foo' not found!
  [1]

With package management enabled, there is still no lock directory in the
source tree. The group inherits the lock that dune generates:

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
  >  (tools foo)
  >  (inherit (context default)))
  > EOF

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1

  $ dune exec foo
  hello from foo

The same when the project has dependencies. The project depends on dep, and
needs-dep needs dep and other. Installing the group solves the project on
demand in the build directory, and the group reuses the dep of that solution:

  $ mkpkg dep <<EOF
  > EOF
  $ mkpkg other <<EOF
  > EOF
  $ mkpkg needs-dep <<EOF
  > depends: [ "dep" "other" ]
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends dep))
  > EOF
  $ sed 's/(tools foo)/(tools needs-dep)/' dune-workspace > dune-workspace.new
  $ mv dune-workspace.new dune-workspace
  $ dune tools install needs-dep
  Solution for _build/.dev-tools.locks/needs-dep:
  - dep.0.0.1
  - needs-dep.0.0.1
  - other.0.0.1
  $ test -e dune.lock
  [1]
  $ ls _build/_private/default/.dev-tool/needs-dep
  needs-dep
  other
