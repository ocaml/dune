A tool group that inherits a context other than the default one.

  $ mkrepo
  $ mkpkg bar 0.0.1
  $ mkpkg bar 0.0.2
  $ mkpkg foo <<EOF
  > depends: [ "bar" ]
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/foo" ]
  >   [ "sh" "-c" "echo 'echo foo with bar %{bar:version}%' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/foo" ]
  > ]
  > EOF

The default context locks bar.0.0.1 and the context alt locks bar.0.0.2:

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock)
  >  (constraints (bar (= 0.0.1))))
  > (lock_dir
  >  (path alt.lock)
  >  (repositories mock)
  >  (constraints (bar (= 0.0.2))))
  > (context default)
  > (context
  >  (default
  >   (name alt)
  >   (lock_dir alt.lock)))
  > (tool_group
  >  (tools foo)
  >  (inherit (context alt) (shared_packages bar)))
  > EOF
  $ dune pkg lock dune.lock alt.lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1
  Solution for alt.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.2

The group is solved against alt:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.2
  - foo.0.0.1

The group builds only foo. bar is built once, in alt:

  $ ls _build/_private/default/.dev-tool/foo
  foo
  $ ls _build/_private/alt/.pkg
  bar
  $ test -e _build/_private/default/.pkg
  [1]

foo is not found from the default context:

  $ dune exec foo
  Error: Program 'foo' not found!
  [1]

From alt it runs:

  $ dune exec --context alt foo
  foo with bar 0.0.2
