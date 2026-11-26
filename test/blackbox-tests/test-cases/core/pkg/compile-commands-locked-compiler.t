A workspace generating its compilation database uses a locked compiler and a
ppx driver from a mounted package. Building the compiler and the driver must
not need the database, nor the workspace rules that compute its entries.

A locked compiler that delegates to the real one:

  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")
  $ mkdir fake-compiler
  $ {
  >   echo '#!/bin/sh'
  >   echo "real_ocaml_bin='$real_ocaml_bin'"
  >   echo 'exec "$real_ocaml_bin/$(basename "$0")" "$@"'
  > } > fake-compiler/compiler
  $ chmod +x fake-compiler/compiler

  $ make_fake_compiler_lockdir "ocamlc ocamlc.opt ocamldep ocamldep.opt \
  >   ocamlmklib ocamlobjinfo ocamlopt ocamlopt.opt ocaml ocamlfind"

A mounted package providing a ppx driver:

  $ mkdir _ppx
  $ (cd _ppx && make_dune_project_with_package 3.25 identity)
  $ cat > _ppx/dune <<'EOF'
  > (library
  >  (public_name identity)
  >  (kind ppx_rewriter)
  >  (ppx.driver (main Identity.main)))
  > EOF
  $ cat > _ppx/identity.ml <<'EOF'
  > let main () =
  >   let input = open_in_bin Sys.argv.(Array.length Sys.argv - 2) in
  >   let contents = really_input_string input (in_channel_length input) in
  >   close_in input;
  >   let output = open_out_bin Sys.argv.(Array.length Sys.argv - 1) in
  >   output_string output contents;
  >   close_out output
  > EOF
  $ make_lockpkg identity <<EOF
  > (version 0.0.1)
  > (depends ocaml-base-compiler)
  > (source (copy $PWD/_ppx))
  > (build (run false))
  > EOF

A workspace with foreign stubs that uses the ppx and generates its compilation
database:

  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (pkg enabled)
  > EOF
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (generate_compile_commands true)
  > (package
  >  (name app)
  >  (allow_empty)
  >  (depends ocaml-base-compiler identity))
  > EOF
  $ cat > dune <<'EOF'
  > (library
  >  (name app)
  >  (preprocess (staged_pps identity))
  >  (foreign_stubs (language c) (names app_stubs)))
  > EOF
  $ echo 'let value = 1' > app.ml
  $ echo 'int app_stub(void) { return 0; }' > app_stubs.c

Building the workspace builds the locked compiler, then the mounted ppx with
it, then the database:

  $ dune build @check
  $ jq '[.[].file]' compile_commands.json
  [
    "app_stubs.c"
  ]
  $ find _build/default -name ppx.exe | dune_cmd count-lines
  1
  $ dune trace cat | jq_dune -r 'processes | .args.prog' | grep ocaml-compiler | sort -u
  .pkg/ocaml-compiler/_install/bin/ocamlc.opt
  .pkg/ocaml-compiler/_install/bin/ocamlopt.opt
  _build/default/.pkg/ocaml-compiler/_install/bin/ocamlc.opt

From a clean build, the mounted ppx builds on its own, without the database.
The default alias builds the database, as it is a target of the context root:

  $ rm -rf _build compile_commands.json
  $ dune build _build/default/.pkg/identity/identity.cma
  $ test ! -e compile_commands.json
  $ dune build
  $ test -e compile_commands.json && echo present || echo absent
  present
