A different producer can replace a copy# target without running a copy
action. Look up the old source after each change.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch first.txt
  $ lookup () {
  >   echo "(library (name foo)) $1" > dune
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   query_ocaml_merlin_pp foo.ml | grep -q UNIT_NAME &&
  >   query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  > }
  $ copy='(rule (action (copy# first.txt foo.ml)))'
  $ lookup "$copy"
   (UNIT_NAME foo)
  $ lookup '(rule (action (write-file foo.ml "")))'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

Replacing the output after dropping the workspace cache, after removing a
former sibling, or after deleting the file should also forget the old source.

  $ replacement='(rule (action (write-file foo.ml "")))'
  $ lookup "$copy"
   (UNIT_NAME foo)
  $ mv _build/.db _old-db
  $ echo '(rule (action (write-file marker "")))' >> dune
  $ dune build marker
  $ query_ocaml_merlin_pp first.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
  $ lookup "$replacement"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup '(rule (action (progn (write-file a "") (copy# first.txt foo.ml))))'
   (UNIT_NAME foo)
  $ lookup "$replacement"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup "$copy"
   (UNIT_NAME foo)
  $ mv _build/default/foo.ml _old-output
  $ lookup "$replacement"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

An ocamllex rule replaces the intermediate copy. The old source should
no longer resolve through bar.ml, just as in a fresh build.

  $ chain='(rule (action (copy# bar.ml foo.ml)))'
  $ lookup "$chain (rule (action (copy# first.txt bar.ml)))"
   (UNIT_NAME foo__Bar)
  $ echo 'rule token = parse eof { () }' > bar.mll
  $ lookup "$chain (ocamllex bar)"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ mv _build _with_copies
  $ lookup "$chain (ocamllex bar)"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

Both copy_files and a handwritten source can preserve the exact bytes
of the generated file, including its line directive.

  $ lookup "$copy"
   (UNIT_NAME foo)
  $ mkdir src
  $ cp _build/default/foo.ml src/foo.ml
  $ lookup '(copy_files src/foo.ml)'
   (UNIT_NAME foo)
  $ lookup "$copy"
   (UNIT_NAME foo)
  $ cp _build/default/foo.ml foo.ml
  $ lookup ''
   (UNIT_NAME foo)

Compare with a clean build.

  $ mv _build _previous
  $ lookup ''
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
