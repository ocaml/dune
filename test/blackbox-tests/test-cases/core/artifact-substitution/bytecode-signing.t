Plain bytecode should not be signed after artifact substitution.

  $ make_dune_project_with_package 3.6 signing
  $ cat > dune <<'EOF'
  > (executable
  >  (public_name main)
  >  (modes byte))
  > EOF
  $ cat > main.ml <<'EOF'
  > let placeholder = "%%DUNE_PLACEHOLDER:40:repeat:1:5:hello%%"
  > let () = print_endline (String.trim placeholder)
  > EOF
  $ dune build @install

Use a rejecting signer that logs the output of the bytecode it receives.

  $ cat > codesign <<'EOF'
  > #!/bin/sh
  > ocamlrun "$4" > "$0.log"
  > exit 1
  > EOF
  $ chmod +x codesign

Installation succeeds without invoking the signer.

  $ PATH="$PWD:$PATH" dune install --prefix _install
  $ test ! -e codesign.log
  $ ocamlrun _install/bin/main
  =5:hello
