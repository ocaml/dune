Merlin falls back to input.ml when looking up input.txt, even though
input.txt was copied to output.ml in a different library.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 43' > input.ml
  $ cat > dune <<EOF
  > (library (name input) (modules input))
  > (library (name output) (modules output))
  > (rule (action (copy# input.txt output.ml)))
  > EOF
  $ dune build .merlin-conf/lib-input .merlin-conf/lib-output output.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME input)

The same happens when the copy is in a subdirectory.

  $ mkdir lib
  $ echo '(library (name input))' > dune
  $ cat > lib/dune <<EOF
  > (library (name output))
  > (rule (action (copy# ../input.txt output.ml)))
  > EOF
  $ dune build .merlin-conf/lib-input lib/.merlin-conf/lib-output lib/output.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME input)

The filename fallback still works for other files.

  $ query_ocaml_merlin_pp input.pp.ml | grep UNIT_NAME
   (UNIT_NAME input)
