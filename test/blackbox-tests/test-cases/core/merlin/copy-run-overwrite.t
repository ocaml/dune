The external command replaces the entire output of copy#, including its
line directive. Merlin still associates input.txt with foo.ml.

  $ make_dune_project 3.25
  $ echo 'let value = 1' > input.txt
  $ echo 'let value = 2' > other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# input.txt foo.ml)
  >    (run cp %{dep:other.txt} foo.ml))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ cat _build/default/foo.ml
  let value = 2
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
