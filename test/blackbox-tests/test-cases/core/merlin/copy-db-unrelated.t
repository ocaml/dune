Once a copy# mapping exists, even a build that only requests an unrelated
target reads the Merlin copy database.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input.txt
  $ cat > dune <<EOF
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (action (write-file marker "")))
  > EOF
  $ dune build foo.ml
  $ test -f _build/.copy-db
  $ DUNE_TRACE=persistent dune build marker
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
  load
