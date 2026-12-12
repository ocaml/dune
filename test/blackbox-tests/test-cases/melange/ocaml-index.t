@ocaml-index builds the OCaml index but skips the Melange indexes.

  $ make_melange_project 3.25 1.0
  $ mkdir bin
  $ ln -s "$(which ocaml_index)" bin/ocaml-index
  $ export PATH="$PWD/bin:$PATH"
  $ cat > dune <<EOF
  > (library
  >  (name mixed)
  >  (modules mixed)
  >  (modes :standard melange))
  > (library
  >  (name js_only)
  >  (modules js_only)
  >  (modes melange))
  > EOF
  $ touch mixed.ml js_only.ml
  $ dune build @ocaml-index
  $ test -f _build/default/.mixed.objs/cctx.ocaml-index
  $ test -f _build/default/.mixed.objs/melange/cctx.ocaml-index
  [1]
  $ test -f _build/default/.js_only.objs/melange/cctx.ocaml-index
  [1]

Both Melange indexes can be built explicitly.

  $ dune build .mixed.objs/melange/cctx.ocaml-index .js_only.objs/melange/cctx.ocaml-index
