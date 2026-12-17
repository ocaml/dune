Dev tools should find the project compiler using the same host platform
as automatic locking. A uname under _build should not affect the lookup.

  $ mkrepo
  $ make_mock_ocamllsp_package
  $ mk_ocaml 5.2.0
  $ setup_ocamllsp_workspace
  $ make_named_package_project foo 3.16 "(ocaml (= 5.2.0))"

  $ mkdir -p _build/bin bin
  $ printf '#!/bin/sh\necho riscv64\n' > _build/bin/uname
  $ printf '#!/bin/sh\necho x86_64\n' > bin/uname
  $ chmod +x _build/bin/uname bin/uname
  $ unset DUNE_CONFIG__ARCH
  $ export PATH="$PWD/_build/bin:$PWD/bin:$PATH"

  $ dune tools exec ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-lsp-server.0.0.1
       Running 'ocamllsp'
  hello from fake ocamllsp
