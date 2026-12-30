Source directories whose names look like temporary files of editors.

  $ make_dune_project 3.25
  $ for dir in 4913 '#fixtures#' normal; do
  >   mkdir "$dir"
  >   echo "(rule (alias runtest) (action (echo \"$dir\\n\")))" > "$dir/dune"
  > done

Dune does not ignore them:

  $ dune runtest
  #fixtures#
  4913
  normal
