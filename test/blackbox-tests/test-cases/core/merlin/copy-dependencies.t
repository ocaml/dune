A rule uses copy# to generate a module and an unrelated file. Each copy
reads its source path from a separate generated file.

  $ make_dune_project 3.16
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo data > data.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (with-stdout-to ml-source (echo input.txt))))
  > (rule (action (with-stdout-to data-source (echo data.txt))))
  > (rule
  >  (action
  >   (progn
  >    (copy# %{read:ml-source} foo.ml)
  >    (copy# %{read:data-source} output.txt))))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ test ! -e _build/default/ml-source
  $ test ! -e _build/default/data-source
  $ test ! -e _build/default/foo.ml
  $ query_ocaml_merlin_pp input.txt | grep ERROR
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Building the rule itself still expands both sources.

  $ dune build foo.ml
  $ test -e _build/default/ml-source
  $ test -e _build/default/data-source
  $ test -e _build/default/output.txt
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp data.txt | grep ERROR
  ((ERROR "No config found for file data.txt. Try calling 'dune build'."))
