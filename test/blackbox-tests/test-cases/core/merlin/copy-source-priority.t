The library using a copy of source.ml sorts before the library that owns
source.ml. Merlin returns the copy's configuration for both files.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > source.ml
  $ cat > dune <<EOF
  > (library (name copied) (modules copied))
  > (library (name source) (modules source))
  > (rule (action (copy# source.ml copied.ml)))
  > EOF
  $ dune build .merlin-conf/lib-copied .merlin-conf/lib-source copied.ml
  $ query_ocaml_merlin_pp copied.ml | grep UNIT_NAME
   (UNIT_NAME copied)
  $ query_ocaml_merlin_pp source.ml | grep UNIT_NAME
   (UNIT_NAME copied)
