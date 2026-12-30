Run `dune fmt` in a workspace without a context named `default`.

  $ make_dune_project 3.25
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (context (default (name named)))
  > EOF
  $ echo 'let x = 1' > foo.ml
  $ touch .ocamlformat
  $ mkdir .bin
  $ cat > .bin/ocamlformat <<'EOF'
  > #!/bin/sh
  > cat "$2"
  > EOF
  $ chmod +x .bin/ocamlformat
  $ export PATH="$PWD/.bin:$PATH"
  $ export DUNE_CONFIG__LOCK_DEV_TOOL=disabled

Building the alias works:

  $ dune build @fmt

So does `dune fmt`:

  $ dune fmt --preview
