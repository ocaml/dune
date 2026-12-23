The action copies a file but does not produce all its declared targets.
The mapping is still published.

  $ make_dune_project 3.25
  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets foo.ml missing) (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ dune build foo.ml 2>&1 | grep 'failed to generate'
  Error: Rule failed to generate the following targets:
  [1]
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)
