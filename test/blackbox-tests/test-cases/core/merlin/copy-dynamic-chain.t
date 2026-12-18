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

Rebuilding just the intermediate in a later watch build preserves its
link to foo.ml.

  $ mv _build _previous
  $ start_dune @idle
  $ build .merlin-conf/lib-foo foo.ml
  Success
  $ echo 'let value = 43' > input.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build intermediate.txt
  Success
  $ stop_dune_quiet
  $ tail -1 _build/default/intermediate.txt
  let value = 43
  $ query_ocaml_merlin_pp intermediate.txt | grep UNIT_NAME
   (UNIT_NAME foo)
