A plain copy overwrites a copy# destination in the same action.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 1' > first.txt
  $ echo 'let value = 2' > second.txt
  $ echo 'let value = 3' > saved.txt
  $ echo 'let value = 4' > temporary.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (targets foo.ml bar.ml baz.ml intermediate.txt)
  >  (deps first.txt second.txt saved.txt temporary.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# first.txt foo.ml)
  >     (copy second.txt foo.ml)
  >     (copy# saved.txt intermediate.txt)
  >     (copy# intermediate.txt bar.ml)
  >     (copy second.txt intermediate.txt)
  >     (copy# temporary.txt temp.txt)
  >     (copy second.txt temp.txt)
  >     (copy# temp.txt baz.ml)))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml

The plain copy leaves neither input with a copy# mapping to foo.ml.

  $ cat _build/default/foo.ml
  let value = 2
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))

The copy to bar.ml read the intermediate before it was overwritten.

  $ tail -1 _build/default/bar.ml
  let value = 3
  $ query_ocaml_merlin_pp saved.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo__Bar)

The copy to baz.ml read the temporary file after it was overwritten,
so it must not inherit the old source.

  $ tail -1 _build/default/baz.ml
  let value = 2
  $ query_ocaml_merlin_pp temporary.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file temporary.txt. Try calling 'dune build'."))
