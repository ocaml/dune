Locking a tool group that inherits a context.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg baz <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" "baz" ]
  > EOF

The project depends on bar, so the default context's lock dir provides it:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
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

Locking the group before the context has a lock dir solves the context on
demand in the build directory, the same as building would, and locks the group
against that solution:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.1
  - baz.0.0.1
  - foo.0.0.1

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

The group reuses bar from the context and only locks what it adds:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.1
  - baz.0.0.1
  - foo.0.0.1
  $ ls _build/.dev-tools.locks/foo
  bar.pkg
  baz.pkg
  foo.pkg
  lock.dune

A shared package is fixed at the version the context locked. A tool that
needs a different version cannot be solved, even though the repository has it:

  $ mkpkg bar 0.0.2 <<EOF
  > EOF
  $ mkpkg qux <<EOF
  > depends: [ "bar" {= "0.0.2"} ]
  > EOF
  $ cat >> dune-workspace <<EOF
  > (tool_group
  >  (tools qux)
  >  (inherit (context default) (shared_packages bar)))
  > EOF
  $ dune tools install qux
  Error: Unable to solve dependencies for the following lock directories:
  Lock directory _build/.dev-tools.locks/qux:
  Couldn't solve the package dependency formula.
  Selected candidates: bar.0.0.1 qux_tool_group.dev
  - qux -> (problem)
      Rejected candidates:
        qux.0.0.1: Requires bar = 0.0.2
  [1]

After the context moves to bar.0.0.2, installing the group again follows it:

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.2

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.2
  - baz.0.0.1
  - foo.0.0.1
