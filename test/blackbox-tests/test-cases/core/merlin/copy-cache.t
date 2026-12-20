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

Warm the workspace cache with sharing disabled, then remove the mapping.
Restoring it should not rerun the action or rewrite the database twice.

  $ export DUNE_CACHE=disabled
  $ mv _build _shared
  $ dune build .merlin-conf/lib-foo foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ mv _build/.copy-db _copy-db
  $ build_and_trace () {
  >   DUNE_TRACE=action,persistent dune build foo.ml &&
  >   trace_jq '.[]
  >     | select(.args.module == "COPY-LINE-DIRECTIVE-MAP"
  >              or .args.name == "copy-line-directive")
  >     | .args.operation // .name'
  > }
  $ build_and_trace
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ build_and_trace

The same applies when a copy reads a temporary produced by another copy.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target foo.ml) (deps input.txt)
  >  (action (no-infer (progn (copy# input.txt tmp) (copy# tmp foo.ml)))))
  > EOF
  $ dune build foo.ml
  $ build_and_trace
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)

Other commands can demand the same copy without a build request.

  $ mv _build _last
  $ dune build .merlin-conf/lib-foo
  $ dune ocaml inferred-mli foo.ml 2>&1 | grep 'val value'
  +val value : int
  [1]
  $ test -f _build/default/foo.ml
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)
