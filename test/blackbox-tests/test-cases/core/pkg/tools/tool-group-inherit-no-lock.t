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

The project does not use package management. Locking and installing the
group say so:

  $ dune tools lock foo
  File "dune-workspace", lines 8-10, characters 0-54:
   8 | (tool_group
   9 |  (tools foo)
  10 |  (inherit (context default)))
  Error: Tool group "foo" inherits context "default", which does not use
  package management
  Hint: Run 'dune pkg lock', or add (pkg enabled) to dune-workspace
  [1]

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

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1

  $ dune exec foo
  hello from foo
