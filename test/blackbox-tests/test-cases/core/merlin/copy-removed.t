Merlin stops following a copy mapping when an ordinary copy replaces the
copy# rule and the original source no longer contributes to the module.

  $ make_dune_project 3.16
  $ touch original.txt replacement.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# original.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp original.txt | grep UNIT_NAME
   (UNIT_NAME foo)

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy replacement.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp original.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file original.txt. Try calling 'dune build'."))
