The original input of a chain of temporary copies still has a Merlin
configuration when its line directive is more than 8 KiB into the file.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled DUNE_SANDBOX=copy
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps input.txt)
  >  (action (no-infer (progn
  > EOF
  $ src=input.txt
  $ for i in $(seq 1 100); do
  >   dst=$(printf 'tmp%080d' "$i")
  >   echo "(copy# $src $dst)" >> dune
  >   src=$dst
  > done
  $ echo "(copy# $src foo.ml)))))" >> dune
  $ dune build .merlin-conf/lib-foo foo.ml
  $ tail -n 2 _build/default/foo.ml
  # 1 "input.txt"
  let value = 42
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
