The library using a copy of source.ml sorts first, but Merlin should
prefer the configuration of the library that owns source.ml.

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
   (UNIT_NAME source)

An unreadable entry between the two configurations should not prevent
either lookup or terminate the server.

  $ mkdir _build/default/.merlin-conf/lib-other
  $ echo '(File source.ml) (File copied.ml)' \
  >   | dune internal sexp-to-csexp > requests
  $ dune ocaml-merlin < requests > responses
  $ dune internal sexp-pp --format=csexp responses | grep UNIT_NAME
   (UNIT_NAME source)
   (UNIT_NAME copied)
