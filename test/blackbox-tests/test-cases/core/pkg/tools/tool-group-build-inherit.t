Building a tool group that inherits a context.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg baz <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" "baz" ]
  > build: [ "sh" "-c" "echo foo built with bar.%{bar:version}%" ]
  > EOF
  $ mkpkg qux <<EOF
  > depends: [ "bar" ]
  > build: [ "sh" "-c" "echo qux built with bar.%{bar:version}%" ]
  > EOF

The project depends on bar; the group adds foo, which needs bar and baz:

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
  > (tool_group
  >  (tools qux)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

The group has to be locked before it can be built:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  File "dune-workspace", lines 9-11, characters 0-54:
   9 | (tool_group
  10 |  (tools foo)
  11 |  (inherit (context default)))
  Error: Tool group "foo" is not locked.
  Hint: Run 'dune tools lock foo'
  [1]

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - baz.0.0.1
  - foo.0.0.1


Building foo uses the bar of the project. The group builds only the packages
it adds, and bar is built once, among the project's packages:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  foo built with bar.0.0.1
  $ ls _build/_private/default/.dev-tool/foo
  baz
  foo
  $ ls _build/_private/default/.pkg
  bar

Building again does nothing:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target

A second group that also needs bar uses the same one:

  $ dune tools lock qux
  Solution for _build/.dev-tools.locks/qux
  
  Dependencies common to all supported platforms:
  - qux.0.0.1

  $ dune build _build/_private/default/.dev-tool/qux/qux/target
  qux built with bar.0.0.1
  $ ls _build/_private/default/.dev-tool/qux
  qux
  $ ls _build/_private/default/.pkg
  bar

After the project moves to a newer bar, the group's lock directory no longer
matches and has to be locked again:

  $ mkpkg bar 0.0.2 <<EOF
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.2
  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  File "dune-workspace", lines 9-11, characters 0-54:
   9 | (tool_group
  10 |  (tools foo)
  11 |  (inherit (context default)))
  Error: The lock directory of tool group "foo" is out of date: the packages of
  context "default" have changed since it was locked.
  Hint: Run 'dune tools lock foo'
  [1]
  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - baz.0.0.1
  - foo.0.0.1
  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  foo built with bar.0.0.2
