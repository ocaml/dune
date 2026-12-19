Installing a tool group that inherits from a context: only the packages the
context does not have are locked.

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
  - foo.0.0.1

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
  - foo.0.0.1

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
  - foo.0.0.1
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
  - foo.0.0.1
  - ocaml.5.2.0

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
  - foo.0.0.1
