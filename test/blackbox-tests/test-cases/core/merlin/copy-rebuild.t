The Merlin server keeps the first copy mapping even after a rebuild changes
the source of the same target.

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
   (UNIT_NAME foo)
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))

A new server uses the updated mapping.

  $ query_ocaml_merlin_pp first.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
