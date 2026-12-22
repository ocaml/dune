Dune should run ocamlobjinfo in the environment of the context. In particular,
on Windows, the DLLs that ocamlobjinfo depends on are looked up in PATH.

We use a compiler whose ocamlobjinfo records whether it can see a variable set
in the environment of dune:

  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")
  $ mkdir fake-bin
  $ for tool in ocaml ocamlc ocamlopt ocamldep ocamlmklib; do
  >   cat > fake-bin/$tool <<EOF
  > #!/bin/sh
  > exec "$real_ocaml_bin/$tool" "\$@"
  > EOF
  > done
  $ cat > fake-bin/ocamlobjinfo <<EOF
  > #!/bin/sh
  > echo "MY_VAR=\${MY_VAR-<unset>}" >> "$PWD/log"
  > exec "$real_ocaml_bin/ocamlobjinfo" "\$@"
  > EOF
  $ chmod +x fake-bin/*

An installed virtual library:

  $ mkdir vlib
  $ cat > vlib/dune-project <<EOF
  > (lang dune 3.21)
  > (package (name vlib))
  > EOF
  $ cat > vlib/dune <<EOF
  > (library
  >  (public_name vlib)
  >  (virtual_modules virt))
  > EOF
  $ cat > vlib/virt.mli <<EOF
  > val x : int
  > EOF
  $ cat > vlib/other.ml <<EOF
  > let y = 1
  > EOF
  $ dune build --root vlib @install
  $ dune install --root vlib --prefix "$PWD/prefix" --display=quiet

  $ export OCAMLPATH="$PWD/prefix/lib${OCAMLPATH:+:$OCAMLPATH}"
  $ export MY_VAR=visible

ocamlobjinfo is used to compute the dependencies of the modules coming from the
virtual library:

  $ mkdir impl
  $ cat > impl/dune-project <<EOF
  > (lang dune 3.21)
  > EOF
  $ cat > impl/dune <<EOF
  > (library
  >  (name impl)
  >  (implements vlib))
  > EOF
  $ cat > impl/virt.ml <<EOF
  > let x = 1
  > EOF
  $ PATH="$PWD/fake-bin:$PATH" dune build --root impl
  $ sort -u log
  MY_VAR=<unset>
  $ rm log

It is also used to find unused libraries, both on the modules of the stanza and
on the archives of external libraries:

  $ mkdir unused
  $ cat > unused/dune-project <<EOF
  > (lang dune 3.21)
  > EOF
  $ cat > unused/dune <<EOF
  > (executable
  >  (name main)
  >  (libraries unix))
  > EOF
  $ cat > unused/main.ml <<EOF
  > let _ = Unix.getpid
  > EOF
  $ PATH="$PWD/fake-bin:$PATH" dune build --root unused @unused-libs
  $ sort log | uniq -c | sed 's/^ *//'
  2 MY_VAR=<unset>
