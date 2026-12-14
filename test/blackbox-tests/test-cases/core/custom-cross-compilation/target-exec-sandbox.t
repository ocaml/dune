Demonstrate that cross-compilation target_exec does not relocate the wrapped
executable into the sandbox.

Context.map_exe moves the executable from the prog slot into args via
Path.to_absolute_filename, so Action.sandbox never rewrites it to the sandbox
path.

  $ unset OCAMLFIND_TOOLCHAIN
  $ unset OCAMLFIND_CONF

  $ make_dune_project 3.22

  $ cat > hello.ml <<'EOF'
  > let () = print_endline "hello"
  > EOF

  $ cat > dune <<'EOF'
  > (executable
  >  (name hello))
  > 
  > (rule
  >  (target out)
  >  (deps (sandbox always))
  >  (action
  >   (with-stdout-to %{target}
  >    (run ./hello.exe))))
  > EOF

  $ actualocamlc="$(command -v ocamlc)"
  $ mkdir -p etc/findlib.conf.d bin
  $ cat > etc/findlib.conf <<EOF
  > path=""
  > ocamlc="$PWD/notocamlc"
  > EOF
  $ cat > etc/findlib.conf.d/test.conf <<EOF
  > path(test_toolchain)=""
  > ocamlc(test_toolchain)="$PWD/notocamlc-test_toolchain"
  > EOF
  $ cat > notocamlc <<EOF
  > #!/usr/bin/env sh
  > exec "$actualocamlc" "\$@"
  > EOF
  $ cat > notocamlc-test_toolchain <<EOF
  > #!/usr/bin/env sh
  > exec "$actualocamlc" "\$@"
  > EOF
  $ cat > bin/wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "PWD=$PWD"
  > echo "PROG=$1"
  > exec "$@"
  > EOF
  $ chmod +x notocamlc notocamlc-test_toolchain bin/wrapper.sh

  $ export OCAMLFIND_CONF=$PWD/etc/findlib.conf

  $ PATH="$PWD/bin:$PATH" dune build _build/default.test_toolchain/out \
  >   -x test_toolchain --target-exec test_toolchain=wrapper.sh
  $ cat _build/default.test_toolchain/out | dune_cmd subst "$PWD" '$PWD' | dune_cmd subst '[0-9a-f]{32}' '$DIGEST'
  PWD=$PWD/_build/.sandbox/$DIGEST/default.test_toolchain
  PROG=$PWD/_build/default.test_toolchain/hello.exe
  hello
