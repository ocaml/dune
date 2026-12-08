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

Without shared packages, only the compiler is the context's:

  $ dune tools install foo
  Usage: dune tools install [--help] COMMAND …
  dune: unknown command 'foo'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]

  $ (eval $(dune tools env) && foo)
  foo: command not found
  [127]

With shared packages, those are the context's too:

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
  Usage: dune tools install [--help] COMMAND …
  dune: unknown command 'foo'. Must be one of 'dune-release', 'ocaml-index',
        'ocamlearlybird', 'ocamlformat', 'ocamllsp', 'ocamlmerlin', 'odig',
        'odoc', 'opam-publish' or 'utop'
  [1]
