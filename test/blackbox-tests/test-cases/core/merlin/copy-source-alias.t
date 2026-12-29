An input without an extension is also the filename of an unrelated module
without its extension. Both lookups return that module instead of the copy.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input input.ml
  $ cat > dune <<EOF
  > (library (name output))
  > (rule (action (copy# input output.ml)))
  > EOF
  $ dune build .merlin-conf/lib-output output.ml
  $ query_ocaml_merlin_pp input | grep UNIT_NAME
   (UNIT_NAME output__Input)
  $ merlin_configurations --json _build/default/.merlin-conf/lib-output input \
  >   | jq -r '.directives[] | select(.[0] == "UNIT_NAME") | .[1]'
  output__Input

The filename without extension still works for a module with no such copy.

  $ query_ocaml_merlin_pp output | grep UNIT_NAME
   (UNIT_NAME output)
