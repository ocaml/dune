Plain bytecode should not be signed after artifact substitution.

  $ make_dune_project 3.6
  $ touch signing.opam
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (modes byte))
  > (install
  >  (section bin)
  >  (files (main.bc as bytecode)))
  > EOF
  $ cat > main.ml <<'EOF'
  > let () =
  >   print_endline
  >     (String.sub
  >        "%%DUNE_PLACEHOLDER:64:repeat:1:5:hello%%%%%%%%%%%%%%%%%%%%%%%%%%"
  >        0 8)
  > EOF
  $ dune build @install
  $ ocamlrun _build/default/main.bc
  %%DUNE_P

Use a signer stub to record the signing attempt independently of the host's
codesign implementation. Run its input with ocamlrun to show that substitution
has produced valid bytecode, then reject the signing request.

  $ mkdir bin
  $ cat > bin/codesign <<'EOF'
  > #!/bin/sh
  > printf 'signing %s\n' "${4##*/}" > "$SIGN_LOG"
  > ocamlrun "$4" >> "$SIGN_LOG"
  > exit 1
  > EOF
  $ chmod +x bin/codesign
  $ export SIGN_LOG="$PWD/signed"
  $ export PATH="$PWD/bin:$PATH"

CR: Dune attempts to sign the substituted bytecode, causing installation to fail
when the signer rejects it.

  $ dune install --prefix _install
  Command exited with code 1.
  [1]
  $ cat signed
  signing .#bytecode.dune-temp
  =5:hello
