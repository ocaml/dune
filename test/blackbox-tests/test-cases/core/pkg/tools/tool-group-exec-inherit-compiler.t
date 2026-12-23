Running a tool from an inheriting group when the context has a compiler and
the tool's source has to be downloaded.

The source of foo is a tarball, served by the fake curl:

  $ mkdir foo
  $ printf '#!/bin/sh\necho hello from foo\n' > foo/foo.sh
  $ tar cf foo.tar foo
  $ rm -rf foo
  $ checksum=$(md5sum foo.tar | cut -f1 -d' ')
  $ echo foo.tar >> fake-curls
  $ PORT=1

  $ mkrepo
  $ mk_ocaml 5.2.0
  $ mkpkg foo <<EOF
  > depends: [ "ocaml" ]
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "cp foo.sh %{bin}%/foo" ]
  >   [ "chmod" "+x" "%{bin}%/foo" ]
  > ]
  > url {
  >  src: "http://0.0.0.0:$PORT"
  >  checksum: [ "md5=$checksum" ]
  > }
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends (ocaml (= 5.2.0))))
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
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0



The group's lock directory records the compiler too, at the context's
version:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0



"dune exec" downloads the source of foo, builds it with the context's compiler
and runs it:

  $ dune exec foo
  hello from foo

The group built only foo. It did not build a compiler of its own:

  $ ls _build/_private/default/.dev-tool/foo
  foo

A program that has nothing to do with the group still runs:

  $ dune exec echo -- from PATH
  from PATH

The context now uses another compiler package, ocaml-variants:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends (ocaml-variants (= 5.2.0))))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - ocaml-compiler.5.2.0
  - ocaml-variants.5.2.0

The group was locked against the old compiler. dune notices that the context
has changed and asks for the group to be installed again:

  $ dune exec foo
  File "dune-workspace", lines 9-11, characters 0-54:
   9 | (tool_group
  10 |  (tools foo)
  11 |  (inherit (context default)))
  Error: The lock dir is not in sync with the tool group "foo"
  Hint: run dune tools install foo
  [1]

Installed again, the group follows the context:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  - ocaml.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-variants.5.2.0

The group reuses the compiler, ocaml-variants and ocaml-compiler. It builds
the ocaml package itself, because the project no longer depends on it:

  $ ls _build/_private/default/.dev-tool/foo
  foo
  ocaml
