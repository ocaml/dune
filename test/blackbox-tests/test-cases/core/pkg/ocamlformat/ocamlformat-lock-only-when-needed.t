When package management is enabled, "dune fmt" locks ocamlformat only when
some file is to be formatted with it.

  $ setup() {
  >   mkdir "$1" && cd "$1"
  >   mkrepo
  >   make_fake_ocamlformat "0.26.2"
  >   make_ocamlformat_opam_pkg "0.26.2"
  >   setup_dev_tool_workspace
  >   cat > foo.ml <<EOF
  > let () = print_endline "Hello, world"
  > EOF
  > }

A project with no OCaml file:
BUG: ocamlformat is locked even though there is no OCaml file to format.

  $ (setup no-ocaml
  >  rm foo.ml
  >  echo '(lang dune 3.13)' > dune-project
  >  echo '(rule (with-stdout-to   a (echo "")))' > dune
  >  dune fmt --preview)
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  File "dune", line 1, characters 0-0:
  --- dune
  +++ dune.corrected
  @@ -1 +1,4 @@
  -(rule (with-stdout-to   a (echo "")))
  +(rule
  + (with-stdout-to
  +  a
  +  (echo "")))
  [1]

A project formatting only dune files:
BUG: ocamlformat is locked even though only dune files are formatted.

  $ (setup dune-only
  >  printf '(lang dune 3.13)\n(formatting (enabled_for dune))\n' > dune-project
  >  dune fmt --preview)
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2

A project with an OCaml file to format:

  $ (setup ocaml
  >  echo '(lang dune 3.13)' > dune-project
  >  dune fmt --preview)
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]
