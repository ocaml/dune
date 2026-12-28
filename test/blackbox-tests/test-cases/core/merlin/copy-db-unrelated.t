Building an unrelated target should not read the Merlin copy database.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input.txt other.txt
  $ cat > dune <<EOF
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (action (write-file marker %{env:MARKER_VALUE=initial})))
  > (rule (action (copy other.txt other)))
  > EOF
  $ dune build foo.ml
  $ test -f _build/.copy-db
  $ DUNE_TRACE=persistent dune build marker
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
  $ DUNE_TRACE=persistent dune build marker
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
  $ DUNE_TRACE=persistent MARKER_VALUE=updated dune build marker
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'

A plain copy reads the database when it runs, but not on a cache hit.

  $ DUNE_TRACE=persistent dune build other
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
  load
  $ DUNE_TRACE=persistent dune build other
  $ trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
