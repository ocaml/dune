Building the Merlin configuration alone does not register a copy# mapping.
The target is declared explicitly because the action uses no-infer.

  $ make_dune_project 3.16
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps input.txt)
  >  (action (no-infer (copy# input.txt %{target}))))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ test ! -e _build/default/foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Building the target makes the original source visible to Merlin.

  $ dune build foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
