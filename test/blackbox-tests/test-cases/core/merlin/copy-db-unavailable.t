An unreadable Merlin database must not prevent unrelated rules from building.

  $ make_dune_project 3.25
  $ mkdir -p _build/.copy-db
  $ echo '(rule (action (write-file out ok)))' > dune
  $ dune build out

A watch build can still complete when the database cannot be written.
The next request retries the pending write without rebuilding foo.ml.

  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ start_dune
  $ build .merlin-conf/lib-foo foo.ml
  Success
  $ rmdir _build/.copy-db
  $ build .merlin-conf/lib-foo
  Success
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ stop_dune_quiet
