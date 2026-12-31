Source directories whose names look like temporary files of editors.

  $ make_dune_project 3.25
  $ for dir in 4913 '#fixtures#' normal; do
  >   mkdir "$dir"
  >   echo "(rule (alias runtest) (action (echo \"$dir\\n\")))" > "$dir/dune"
  > done

Dune ignores 4913 and #fixtures#, as it does for files with such names:

  $ dune runtest
  normal
