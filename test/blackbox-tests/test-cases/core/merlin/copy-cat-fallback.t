The implementation consumes the copy# target via cat.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo)))
  > (rule (action (with-stdout-to foo.ml (cat foo))))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
