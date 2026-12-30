The redirection overwrites the copy# to tmp before the second copy# reads
it. The final file no longer refers to input.txt.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled DUNE_SANDBOX=copy
  $ echo 'let value = 1' > input.txt
  $ echo 'let value = 2' > other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps input.txt other.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (with-stdout-to tmp (progn (copy# input.txt tmp) (cat other.txt)))
  >     (copy# tmp foo.ml)))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ cat _build/default/foo.ml
  # 1 "tmp"
  let value = 2
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
