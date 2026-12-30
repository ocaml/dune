A copy# action can write through a symlink to another target of the rule.
The original input should still resolve to the generated module.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (targets foo.ml real.txt)
  >  (deps input.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (run ln -s real.txt foo.ml)
  >     (copy# input.txt foo.ml)))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ test -L _build/default/foo.ml
  $ cat _build/default/foo.ml
  # 1 "input.txt"
  let value = 42
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
