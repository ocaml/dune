A target named aaa is not the source of the handwritten aaa.ml.
Only foo.ml is built from input.txt.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 43' > aaa.ml
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt aaa)))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build @check
  $ test ! -e _build/default/aaa
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ merlin_configurations _build/default/.merlin-conf/lib-foo input.txt
  input.txt: ocaml true impl -

Building the unrelated target makes the legacy lookup select aaa.ml.
The typed lookup now considers the mapping ambiguous.

  $ dune build aaa
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo__Aaa)
  $ merlin_configurations _build/default/.merlin-conf/lib-foo input.txt
  input.txt: none
