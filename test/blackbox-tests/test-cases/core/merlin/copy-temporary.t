Merlin follows both copy# actions even though only foo.ml is a rule target.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps input.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# input.txt intermediate.txt)
  >     (copy# intermediate.txt %{target})))))
  > EOF
  $ dune build @check foo.ml
  $ test ! -e _build/default/intermediate.txt
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
