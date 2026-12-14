The input selected at build time is itself produced by copy#.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt intermediate.txt)))
  > (rule (action (with-stdout-to path (echo intermediate.txt))))
  > (rule (action (copy# %{read:path} foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ cat _build/default/foo.ml
  # 1 "intermediate.txt"
  # 1 "input.txt"
  let value = 42
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp intermediate.txt | grep UNIT_NAME
   (UNIT_NAME foo)
