A cache hit for foo.ml does not restore its Merlin mapping when another
rule fails. Make the failing rule depend on foo.ml so the cache lookup
must complete before the failure.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (targets broken missing) (deps foo.ml) (action (write-file broken "")))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Remove just the mapping. The copy action is not executed again.

  $ mv _build/.copy-db _previous
  $ DUNE_TRACE=action dune build broken 2>&1 | grep 'failed to generate'
  Error: Rule failed to generate the following targets:
  [1]
  $ trace_jq '.[] | select(.args.name == "copy-line-directive") | .args.name'
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
