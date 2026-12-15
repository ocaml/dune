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

CR: Compiler lookup sees the uname under _build, unlike automatic locking.

  $ dune tools exec ocamllsp
  Error: Compiler package ocaml-base-compiler not found.
  [1]
