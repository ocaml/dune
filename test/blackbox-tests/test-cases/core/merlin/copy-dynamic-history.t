Changing a static copy# to a dynamic one removes the previous mapping
even when rebuilding only the configuration.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# first.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp first.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Change the source to a dynamic one. Build only the configuration.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (with-stdout-to path (echo second.txt))))
  > (rule (action (copy# %{read:path} foo.ml)))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ test ! -e _build/default/path
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

Repeat from clean.

  $ mv _build _previous
  $ dune build .merlin-conf/lib-foo
  $ cmp _previous/default/.merlin-conf/lib-foo _build/default/.merlin-conf/lib-foo
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ dune build @check
  $ query_ocaml_merlin_pp second.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Change only the value of the dynamic input. Rebuilding the configuration
does not run the selector or change the mapping of the existing module.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (with-stdout-to path (echo first.txt))))
  > (rule (action (copy# %{read:path} foo.ml)))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ cat _build/default/path
  second.txt
  $ query_ocaml_merlin_pp first.txt | grep ERROR
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Rebuilding the producer alone updates the mapping.

  $ dune build foo.ml
  $ cmp _previous/default/.merlin-conf/lib-foo _build/default/.merlin-conf/lib-foo
  $ query_ocaml_merlin_pp first.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp second.txt | grep ERROR
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
