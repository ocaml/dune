A target named aaa is not the source of the handwritten aaa.ml.
Only foo.ml is built from input.txt.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 43' > aaa.ml
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt aaa)))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build @check
  $ test ! -e _build/default/aaa
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ merlin_configurations _build/default/.merlin-conf/lib-foo input.txt
  input.txt: ocaml true impl -

Building the unrelated target should not change either lookup.

  $ dune build aaa
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ merlin_configurations _build/default/.merlin-conf/lib-foo input.txt
  input.txt: ocaml true impl -

Check the directive in the module, not in its extensionless intermediate.
Overwriting the intermediate after the plain copy leaves foo.ml intact.

  $ touch other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# other.txt foo)
  >    (copy foo foo.ml)
  >    (write-file foo "changed"))))
  > EOF
  $ lookup () {
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   query_ocaml_merlin_pp other.txt | grep -E 'UNIT_NAME|ERROR'
  >   merlin_configurations _build/default/.merlin-conf/lib-foo other.txt
  > }
  $ lookup
   (UNIT_NAME foo)
  other.txt: ocaml true impl -

Conversely, keeping the directive only in foo is not enough.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (progn (copy# other.txt foo) (write-file foo.ml ""))))
  > EOF
  $ lookup
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  other.txt: none
