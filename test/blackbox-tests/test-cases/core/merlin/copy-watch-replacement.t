A failed copy# is followed by a successful write-file to the same target.
When the watch server stops it publishes the failed copy's mapping.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets foo.ml missing) (action (copy# input.txt foo.ml)))
  > EOF
  $ start_dune
  $ build .merlin-conf/lib-foo
  Success
  $ build foo.ml
  Failure
  [1]

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (write-file foo.ml "")))
  > EOF
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Success
  $ stop_dune_quiet
  $ test ! -s _build/default/foo.ml
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
