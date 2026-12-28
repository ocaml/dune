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

A command that leaves the copy intact should not drop the mapping.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (progn (copy# input.txt foo.ml) (run cat foo.ml))))
  > EOF
  $ dune build foo.ml
  # 1 "input.txt"
  let value = 1
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
