Restoring a copy# target from the shared cache loses the Merlin mapping
from the original source to the target.

  $ make_dune_project 3.16
  $ export DUNE_CACHE_ROOT="$PWD/.cache" DUNE_CACHE=enabled DUNE_SANDBOX=copy
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Start with an empty build directory but keep the shared cache.

  $ mv _build _previous
  $ DUNE_TRACE=cache dune build @check foo.ml
  $ dune trace cat | jq_dune -s 'cacheHitsMatching("^_build/default/foo[.]ml$")'
  {
    "name": "hit",
    "target": "_build/default/foo.ml"
  }
  $ diff _previous/default/foo.ml _build/default/foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
