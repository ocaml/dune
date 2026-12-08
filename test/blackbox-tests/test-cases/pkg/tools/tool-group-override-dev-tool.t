A tool group named after the package of a builtin dev tool replaces that dev
tool.

  $ mkrepo
  $ mk_ocaml 5.2.0
  $ make_mock_dev_tool_package ocaml-lsp-server ocamllsp "hello from fake ocamllsp"

  $ make_named_package_project x 3.26 "(ocaml (= 5.2.0))"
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
  >  (path _build/.dev-tools.locks/ocaml-lsp-server)
  >  (repositories mock))
  > (tool_group
  >  (tools ocaml-lsp-server)
  >  (lock_dir (repositories mock)))
  > EOF
  $ dune build

The builtin ocamllsp is solved with the project's compiler, but this group is
solved in isolation:

  $ dune tools exec ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-lsp-server.0.0.1
       Running 'ocamllsp'
  hello from fake ocamllsp
