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

When the intermediate file is temporary, Merlin follows its last writer.

  $ check
  let value = 42
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
   (UNIT_NAME foo)
  $ test ! -e _build/default/intermediate.txt

The same happens when the intermediate file is a declared target.

  $ mv _build _previous
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# input.txt intermediate.txt)
  >    (copy# intermediate.txt foo.ml)
  >    (copy# other.txt intermediate.txt))))
  > EOF
  $ check
  let value = 42
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
   (UNIT_NAME foo)
  $ tail -1 _build/default/intermediate.txt
  let value = 43
