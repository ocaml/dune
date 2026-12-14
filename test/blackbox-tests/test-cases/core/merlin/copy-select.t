Merlin follows a copy# through the source chosen by select.

  $ make_dune_project 3.16
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (rule (action (copy# input.txt foo.selected.ml)))
  > (library
  >  (name foo)
  >  (libraries (select foo.ml from (-> foo.selected.ml))))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ test ! -e _build/default/foo.selected.ml
  $ test ! -e _build/default/foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Building the selected module leaves the mapping unchanged.

  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
