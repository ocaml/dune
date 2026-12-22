Environment isolation and dependency precedence when locked packages depend on
workspace packages:
- Ambient host OCAMLPATH and CAML_LD_LIBRARY_PATH must not leak into a locked
package whose only dependency is a workspace package.
- When locked package `l1` depends on locked package `l2` which depends on
workspace package `myws`, downstream `l2` must precede upstream `myws` in
OCAMLPATH, PATH, and binary lookup (`(run shared-tool)`), and `l2`'s
`exported_env` must not be overridden by `myws`.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > EOF

  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name myws) (modules myws))
  > (executable (name tool) (public_name shared-tool) (package myws) (modes byte) (modules tool))
  > EOF
  $ cat > src/myws.ml <<EOF
  > let x = 1
  > EOF
  $ cat > src/tool.ml <<EOF
  > let () =
  >   let oc = open_out Sys.argv.(1) in
  >   output_string oc "from-ws\n";
  >   close_out oc
  > EOF

  $ make_lockdir
  $ make_lockpkg ws_only <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (build
  >  (system "echo OCAMLPATH=\$OCAMLPATH > env.txt; echo CAML_LD=\$CAML_LD_LIBRARY_PATH >> env.txt"))
  > (install
  >  (system "mkdir -p %{share}/ws_only && cp env.txt %{share}/ws_only/"))
  > EOF

  $ make_lockpkg l2 <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (install
  >  (system "mkdir -p %{bin} %{lib}/l2 && printf '#!/bin/sh\necho from-l2 > \"\$1\"\n' > %{bin}/shared-tool && chmod +x %{bin}/shared-tool"))
  > (exported_env
  >  (= OCAMLPATH /from-l2-exported))
  > EOF

  $ make_lockpkg l1 <<EOF
  > (version 0.0.1)
  > (depends l2)
  > (build
  >  (progn
  >   (system "echo OCAMLPATH=\$OCAMLPATH > out.txt")
  >   (system "echo \$PATH | tr ':' '\n' | grep -E '(.pkg/l2/target/bin|.packages/.*/bin)' | head -n 2 >> out.txt")
  >   (run shared-tool tool.txt)))
  > (install
  >  (system "mkdir -p %{share}/l1 && cp out.txt tool.txt %{share}/l1/"))
  > EOF

Case 1: ambient host OCAMLPATH / CAML_LD_LIBRARY_PATH with workspace-only dep.

  $ OCAMLPATH=/host/leaked/lib CAML_LD_LIBRARY_PATH=/host/leaked/stublibs \
  >   dune build _build/_private/default/.pkg/ws_only/target
  $ cat _build/_private/default/.pkg/ws_only/target/share/ws_only/env.txt | censor
  OCAMLPATH=$PWD/_build/_private/default/.packages/$DIGEST/lib:/host/leaked/lib
  CAML_LD=$PWD/_build/_private/default/.packages/$DIGEST/lib/stublibs:/host/leaked/stublibs

Case 2: L1 -> L2 -> myws precedence (L2 must take precedence over upstream myws).

  $ dune build _build/_private/default/.pkg/l1/target
  $ cat _build/_private/default/.pkg/l1/target/share/l1/out.txt | censor
  OCAMLPATH=$PWD/_build/_private/default/.packages/$DIGEST/lib:/from-l2-exported
  $PWD/_build/_private/default/.packages/$DIGEST/bin
  $PWD/_build/_private/default/.pkg/l2/target/bin
  $ cat _build/_private/default/.pkg/l1/target/share/l1/tool.txt
  from-ws
