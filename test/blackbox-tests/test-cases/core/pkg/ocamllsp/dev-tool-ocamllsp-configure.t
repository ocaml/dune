Test that adding constraints to ocamllsp via its tool group works.

  $ mkrepo
  $ mk_ocaml 5.2.0
  $ mkpkg ocaml-lsp-server <<EOF
  > depends: ["ocamlbuild"]
  > install: [
  >  [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/ocamllsp" ]
  >  [ "sh" "-c" "echo 'echo hello from fake ocamllsp' >> %{bin}%/ocamllsp" ]
  >  [ "chmod" "a+x" "%{bin}%/ocamllsp" ]
  > ]
  > EOF

  $ mkpkg ocamlbuild 0.0.1
  $ mkpkg ocamlbuild 0.0.2
  $ mkpkg ocamlbuild 0.0.3

  $ make_named_package_project foo 3.21 "(ocaml (= 5.2.0))"

Add ocamlbuild 0.0.2 as a constraint to make sure the solver picks the correct
version, with the group solved on its own:

  $ cat > dune-workspace << EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (tool_group
  >  (name ocaml-lsp-server)
  >  (tools ocaml-lsp-server (ocamlbuild (= 0.0.2)))
  >  (executables ocamllsp)
  >  (lock_dir (repositories mock)))
  > (lock_dir
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF

  $ dune tools install ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-lsp-server.0.0.1
  - ocamlbuild.0.0.2

Same with the group inheriting the default context, so that it is solved with
the project's compiler:

  $ cat > dune-workspace << EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (tool_group
  >  (name ocaml-lsp-server)
  >  (tools ocaml-lsp-server (ocamlbuild (= 0.0.2)))
  >  (executables ocamllsp)
  >  (inherit (context default)))
  > (lock_dir
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF

  $ dune tools install ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-lsp-server.0.0.1
  - ocamlbuild.0.0.2
