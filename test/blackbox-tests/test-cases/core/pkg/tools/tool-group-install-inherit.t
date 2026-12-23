Installing a tool group that inherits from a context: the tools are solved
with the context's compiler, and with the context's versions of the shared
packages.

  $ mkrepo
  $ mk_ocaml 5.2.0
  $ mk_ocaml 5.3.0
  $ mkpkg bar 1
  $ mkpkg bar 2
  $ mkpkg foo <<EOF
  > depends: [ "bar" "ocaml" ]
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/foo" ]
  >   [ "sh" "-c" "echo 'echo hello from foo' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/foo" ]
  > ]
  > EOF

  $ make_named_package_project x 3.26 "(ocaml (= 5.2.0)) (bar (= 1))"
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

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0

The compiler is the context's. So is bar, since the context's version works:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.1
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0

  $ (eval $(dune tools env) && foo)
  hello from foo

With bar shared, the result is the same:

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
  >  (inherit
  >   (context default)
  >   (shared_packages bar)))
  > EOF

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.1
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0

A group inheriting another context is only usable from that context, so
`dune tools env` leaves it out:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (lock_dir
  >  (path other.lock)
  >  (repositories mock))
  > (context (default))
  > (context (default (name other) (lock_dir other.lock)))
  > (tool_group
  >  (tools foo)
  >  (inherit (context other)))
  > EOF

  $ dune pkg lock other.lock
  Solution for other.lock
  
  Dependencies common to all supported platforms:
  - bar.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.1
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  $ (eval $(dune tools env) && command -v foo || echo "foo is not in PATH")
  foo is not in PATH

The tools are built with the exact same compiler as the context, not just the
same version of OCaml: a context using `ocaml-variants` shares it.

  $ make_named_package_project x 3.26 "(ocaml-variants (= 5.2.0)) (bar (= 1))"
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

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.1
  - ocaml-compiler.5.2.0
  - ocaml-variants.5.2.0
  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.1
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-variants.5.2.0

The context's pins are inherited too:

  $ mkdir _bar
  $ cat > _bar/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name bar) (allow_empty))
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (pin
  >  (url "file://$PWD/_bar")
  >  (package
  >   (name bar)
  >   (version 3)))
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends (ocaml (= 5.2.0)) bar))
  > EOF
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
  >  (inherit
  >   (context default)
  >   (shared_packages bar)))
  > EOF

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.3
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.3
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0

A pin also applies to a package that only the group needs. The project pins
baz at version 3 without depending on it, and needs-baz depends on baz:

  $ mkpkg baz 1
  $ mkpkg needs-baz <<EOF
  > depends: [ "baz" ]
  > EOF
  $ mkdir _baz
  $ cat > _baz/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name baz) (allow_empty))
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (pin
  >  (url "file://$PWD/_baz")
  >  (package
  >   (name baz)
  >   (version 3)))
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends (ocaml (= 5.2.0))))
  > EOF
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
  >  (tools needs-baz)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install needs-baz
  Solution for _build/.dev-tools.locks/needs-baz:
  - baz.3
  - needs-baz.0.0.1
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0

A tool that the project itself depends on is taken from the context:

  $ make_mock_dev_tool_package both both "hello from both"
  $ make_named_package_project x 3.26 both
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
  >  (tools both)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install both
  Solution for _build/.dev-tools.locks/both:
  - both.0.0.1
  $ ls _build/_private/default/.pkg/both/target/bin
  both
  $ test -e _build/_private/default/.dev-tool/both
  [1]

Relocking the context can change a dependency without changing any version.
The project has p.1 and q.1; check-q shares p and needs its own q.2:

  $ mkpkg p 1 </dev/null
  $ mkpkg q 1 </dev/null
  $ mkpkg q 2 </dev/null
  $ mkpkg check-q <<EOF
  > depends: [ "p" "q" {= "2"} ]
  > build: [ "sh" "-c" "test %{q:version}% = 2" ]
  > EOF
  $ make_named_package_project x 3.26 "p (q (= 1))"
  $ sed 's/(tools both)/(tools check-q)/' dune-workspace > dune-workspace.new
  $ mv dune-workspace.new dune-workspace
  $ dune pkg lock > /dev/null 2>&1
  $ dune tools install check-q
  Solution for _build/.dev-tools.locks/check-q:
  - check-q.0.0.1
  - p.1
  - q.2
  $ ls _build/_private/default/.dev-tool/check-q
  check-q
  q

p.1 now depends on q, so the project builds it against q.1. check-q still
builds, with q.2:

  $ mkpkg p 1 <<EOF
  > depends: [ "q" ]
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ dune build _build/_private/default/.dev-tool/check-q/check-q/target
