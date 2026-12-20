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

A generator outside user rules can also replace a copy.

  $ chain='(rule (action (copy# bar.ml foo.ml)))'
  $ lookup "$chain (rule (action (copy# first.txt bar.ml)))"
   (UNIT_NAME foo__Bar)
  $ echo 'rule token = parse eof { () }' > bar.mll
  $ lookup "$chain (ocamllex bar)"
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ mv bar.mll _bar.mll

Both copy_files and a handwritten source can preserve the exact bytes
of the generated file, including its line directive.

  $ lookup "$copy"
   (UNIT_NAME foo)
  $ mkdir src
  $ cp _build/default/foo.ml src/foo.ml
  $ lookup '(copy_files src/foo.ml)'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup "$copy"
   (UNIT_NAME foo)
  $ cp _build/default/foo.ml foo.ml
  $ lookup ''
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

Compare with a clean build.

  $ mv _build _previous
  $ lookup ''
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
