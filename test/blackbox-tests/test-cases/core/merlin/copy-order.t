A second write to an intermediate file should not change the source of
a copy that has already consumed it.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 43' > other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (target foo.ml)
  >  (deps input.txt other.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# input.txt intermediate.txt)
  >     (copy# intermediate.txt foo.ml)
  >     (copy# other.txt intermediate.txt)))))
  > EOF
  $ check () {
  >   dune build @check foo.ml &&
  >   tail -1 _build/default/foo.ml &&
  >   query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  >   query_ocaml_merlin_pp other.txt | grep -E 'UNIT_NAME|ERROR'
  > }

The temporary file is overwritten after the copy to foo.ml.

  $ check
  let value = 42
   (UNIT_NAME foo)
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ test ! -e _build/default/intermediate.txt

The same happens when the intermediate file is a declared target.

  $ with_intermediate () {
  >   cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    $1
  >    (copy# intermediate.txt foo.ml)
  >    (copy# other.txt intermediate.txt))))
  > EOF
  >   check
  > }
  $ mv _build _previous
  $ with_intermediate '(copy# input.txt intermediate.txt)'
  let value = 42
   (UNIT_NAME foo)
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ tail -1 _build/default/intermediate.txt
  let value = 43

The copy to foo.ml reads a redirected file before a later copy#
overwrites the intermediate with other.txt.

  $ mv _build _previous2
  $ with_intermediate '(with-stdout-to intermediate.txt (cat input.txt))'
  let value = 42
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ tail -1 _build/default/intermediate.txt
  let value = 43

When a copy# also writes the redirected output, check which write survives.

  $ mv _build _previous3
  $ redirect () {
  >   echo "(library (name foo))" > dune
  >   echo "(rule (action (with-stdout-to foo.ml (progn $1))))" >> dune
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   cat _build/default/foo.ml &&
  >   query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  > }
  $ redirect '(copy# input.txt foo.ml) (cat other.txt)'
  let value = 43
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ redirect '(run cat %{dep:other.txt}) (copy# input.txt foo.ml)'
  # 1 "input.txt"
  let value = 42
   (UNIT_NAME foo)
