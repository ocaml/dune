Test the environment a dev tool is run in when it needs something from its
dependencies at run time.

  $ mkrepo
  $ mk_ocaml 5.2.0
  $ setup_ocamllsp_workspace

"envdep" exports a variable:
  $ mkpkg envdep <<EOF
  > setenv: [ [ DEV_TOOL_DEP_VAR = "from envdep" ] ]
  > EOF

Make a fake ocamllsp package that depends on "envdep" and prints that variable
and CAML_LD_LIBRARY_PATH when run:
  $ mkpkg ocaml-lsp-server <<'EOF'
  > depends: [ "envdep" ]
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/ocamllsp" ]
  >   [ "sh" "-c" "echo 'echo var=$DEV_TOOL_DEP_VAR' >> %{bin}%/ocamllsp" ]
  >   [ "sh" "-c" "echo 'echo stublibs=$CAML_LD_LIBRARY_PATH' >> %{bin}%/ocamllsp" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/ocamllsp" ]
  > ]
  > EOF

  $ make_named_package_project foo 3.16 "(ocaml (= 5.2.0))"

  $ dune build

Run the dev tool once and keep what it prints:
  $ dune tools exec ocamllsp > output
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - envdep.0.0.1
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  - ocaml-lsp-server.0.0.1
       Running 'ocamllsp'

Known issue: the dev tool is run without the environment of its dependencies.
The variable exported by "envdep" is empty:
  $ grep '^var=' output
  var=

And the stub libraries directory of "envdep" is not in CAML_LD_LIBRARY_PATH:
  $ tr : '\n' < output | grep -c 'envdep/target/lib/stublibs'
  0
  [1]
