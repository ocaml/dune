Building an unrelated target should not read the Merlin copy database,
even on a cache miss or when replacing a directory target.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input.txt other.txt
  $ cat > dune <<EOF
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (action (write-file marker %{env:MARKER_VALUE=initial})))
  > (rule (targets (dir gen))
  >  (action
  >   (no-infer
  >    (progn (run mkdir gen) (write-file gen/data %{env:MARKER_VALUE=initial})))))
  > (rule (action (copy other.txt other)))
  > EOF
  $ dune build foo.ml
  $ test -f _build/.copy-db
  $ trace_copy_db () {
  >   DUNE_TRACE=persistent dune build "$1" &&
  >   trace_jq '.[] | select(.args.module == "COPY-LINE-DIRECTIVE-MAP") | .args.operation'
  > }
  $ trace_copy_db marker
  $ trace_copy_db marker
  $ MARKER_VALUE=updated trace_copy_db marker
  $ trace_copy_db gen
  $ MARKER_VALUE=updated trace_copy_db gen
  $ cat _build/default/gen/data
  updated

A plain copy reads the database when it runs, but not on a cache hit.

  $ trace_copy_db other
  load
  $ trace_copy_db other
