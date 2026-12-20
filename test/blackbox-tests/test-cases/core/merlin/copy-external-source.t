Switching a copy# source from a local file to an external one removes
Merlin's mapping for the old source.

  $ export DUNE_CACHE=disabled
  $ echo 'let value = 2' > outside.txt
  $ outside=$(dune_cmd native-path "$PWD/outside.txt")
  $ mkdir project
  $ cd project
  $ make_dune_project 3.25
  $ echo 'let value = 1' > original.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{env:COPY_SOURCE=original.txt} foo.ml)))
  > EOF
  $ unset COPY_SOURCE
  $ dune build .merlin-conf/lib-foo foo.ml
  $ query_ocaml_merlin_pp original.txt | grep UNIT_NAME
   (UNIT_NAME foo)

  $ export COPY_SOURCE="$outside"
  $ dune build .merlin-conf/lib-foo foo.ml
  $ tail -1 _build/default/foo.ml
  let value = 2
  $ query_ocaml_merlin_pp original.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file original.txt. Try calling 'dune build'."))

A clean build produces the same file and the same lookup result.

  $ mv _build _previous
  $ dune build .merlin-conf/lib-foo foo.ml
  $ diff _previous/default/foo.ml _build/default/foo.ml
  $ query_ocaml_merlin_pp original.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file original.txt. Try calling 'dune build'."))
