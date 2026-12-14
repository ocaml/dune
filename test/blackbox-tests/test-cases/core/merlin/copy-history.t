Merlin stops following a previous copy# mapping even when the line directive
survives in the final target.

  $ make_dune_project 3.16
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > original.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# original.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp original.txt | grep UNIT_NAME
   (UNIT_NAME foo)

The copy# now targets an intermediate file. An ordinary copy preserves
the directive but does not register a mapping to foo.ml.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# original.txt intermediate.txt)))
  > (rule (action (copy intermediate.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp original.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file original.txt. Try calling 'dune build'."))

A fresh build produces identical output and the same Merlin configuration.

  $ mv _build _previous
  $ dune build @check foo.ml
  $ diff _previous/default/foo.ml _build/default/foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp original.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file original.txt. Try calling 'dune build'."))
