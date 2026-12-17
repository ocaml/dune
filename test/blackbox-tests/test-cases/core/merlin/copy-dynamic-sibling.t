A plain copy does not acquire a Merlin mapping from an unrelated copy#
with a dynamic destination, even if its contents include a directive.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 44' > ghost.txt
  $ echo '# 1 "ghost.txt"' > plain.txt
  $ echo 'let value = 42' >> plain.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (with-stdout-to destination (echo extra.txt))))
  > (rule
  >  (targets foo.ml extra.txt)
  >  (deps input.txt plain.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy plain.txt foo.ml)
  >     (copy# input.txt %{read:destination})))))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp ghost.txt | grep ERROR
  ((ERROR "No config found for file ghost.txt. Try calling 'dune build'."))

A copy# through a temporary still resolves to its original input.

  $ mv _build _previous
  $ echo 'let value = 43' > other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (with-stdout-to destination (echo extra.txt))))
  > (rule
  >  (targets foo.ml extra.txt)
  >  (deps input.txt other.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# input.txt temp.txt)
  >     (copy# temp.txt foo.ml)
  >     (copy# other.txt %{read:destination})))))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
