The Merlin server follows the new source of a copy# target after a rebuild.

  $ make_dune_project 3.16
  $ touch first.txt second.txt
  $ build () {
  >   echo '(library (name foo))' > dune
  >   echo "(rule (action (copy# $1 foo.ml)))" >> dune
  >   dune build @check foo.ml
  > }
  $ build first.txt

Wait for the first response before rebuilding, keeping the server running.

  $ {
  >   echo '(File first.txt)' | dune internal sexp-to-csexp
  >   wait_for_line_with_timeout responses '.*UNIT_NAME.*' 500 || exit 1
  >   build second.txt >&2
  >   echo '(File first.txt) (File second.txt)' | dune internal sexp-to-csexp
  > } | dune ocaml-merlin > responses
  $ dune internal sexp-pp --format=csexp responses | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
   (UNIT_NAME foo)

A new server sees the same mapping.

  $ query_ocaml_merlin_pp first.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
