A plain copy overwrites a copy# destination. The module contains only
the second input, and neither input has a copy# mapping.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps first.txt second.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# first.txt foo.ml)
  >     (copy second.txt foo.ml)))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ cat _build/default/foo.ml
  let value = 43
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
