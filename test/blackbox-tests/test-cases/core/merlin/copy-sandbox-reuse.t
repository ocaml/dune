Two separate rules use the same temporary filename in distinct sandboxes.
Building the second target loses the first source's mapping.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps first.txt)
  >  (action (no-infer (progn (copy# first.txt temp.txt) (copy# temp.txt foo.ml)))))
  > (rule
  >  (target bar.ml)
  >  (deps second.txt)
  >  (action (no-infer (progn (copy# second.txt temp.txt) (copy# temp.txt bar.ml)))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ dune build bar.ml
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo__Bar)
