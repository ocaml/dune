The JavaScript archives of the standard library and of the libraries of a
locked compiler, which installs them under its own prefix.

A fake JavaScript compiler writes a marker to its output.

  $ make_fake_jsoo

A locked compiler delegating to the real one, with its standard library and
str under its prefix:

  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")
  $ mkdir fake-compiler
  $ cat > fake-compiler/compiler <<EOF
  > #!/bin/sh
  > OCAMLLIB="\$(cd "\$(dirname "\$0")/../lib/ocaml" && pwd)"
  > export OCAMLLIB
  > exec "$real_ocaml_bin/\$(basename "\$0")" "\$@"
  > EOF
  $ chmod +x fake-compiler/compiler
  $ make_fake_compiler_lockdir "ocamlc ocamlc.opt ocamldep ocamldep.opt \
  >   ocamlopt ocamlopt.opt" "*.cmi stdlib.cma std_exit.cmo stdlib str"

Another package describes str under another name. Its META points into the
compiler's directory.

  $ make_lockpkg metaonly <<'EOF'
  > (version 1.0)
  > (depends ocaml-base-compiler)
  > (build
  >  (progn
  >   (write-file META "directory = \"+str\"\narchive(byte) = \"str.cma\"\narchive(native) = \"str.cmxa\"\n")
  >   (write-file metaonly.install "lib_root: [ \"META\" {\"strx/META\"} ]")))
  > EOF
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name main) (dir .) (depends ocaml-base-compiler metaonly))
  > EOF
  $ echo '(executable (name main) (modes js) (libraries str strx))' > dune
  $ echo 'let () = ignore (Str.regexp "x")' > main.ml

  $ dune build ./main.bc.js
  $ cat _build/default/main.bc.js
  fake JS compiler

The archives of the standard library, of the compiler's library, and of the
library described by the other package:

  $ find _build/default/.js -name '*.cma.js' | sort
  _build/default/.js/default/.pkg/metaonly/strx/str.cma.js
  _build/default/.js/default/.pkg/ocaml-compiler/stdlib/stdlib.cma.js
  _build/default/.js/default/.pkg/ocaml-compiler/str/str.cma.js
