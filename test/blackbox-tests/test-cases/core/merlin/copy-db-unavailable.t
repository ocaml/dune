An unreadable Merlin database must not prevent unrelated rules from building.

  $ make_dune_project 3.25
  $ mkdir -p _build/.copy-db
  $ echo '(rule (action (write-file out ok)))' > dune
  $ dune build out

A lookup that needs the database should report a missing configuration
without preventing the next request for a known module.

  $ echo '(library (name foo))' >> dune
  $ touch foo.ml
  $ dune build .merlin-conf/lib-foo
  $ echo '(File foo.ml) (File input.txt) (File foo.ml)' \
  >   | dune internal sexp-to-csexp > requests
  $ dune ocaml-merlin < requests > responses
  $ dune internal sexp-pp --format=csexp responses | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
   (UNIT_NAME foo)

Make the database unwritable after the watch server has loaded it. The
next request retries the write without having to rebuild the copy.

  $ rmdir _build/.copy-db
  $ touch input.txt
  $ cat >> dune <<EOF
  > (rule (action (copy# foo.ml warmup)))
  > (rule (action (copy# input.txt bar.ml)))
  > EOF
  $ start_dune
  $ build .merlin-conf/lib-foo warmup
  Success
  $ rm -f _build/.copy-db
  $ mkdir _build/.copy-db
  $ build bar.ml
  Success
  $ rmdir _build/.copy-db
  $ build bar.ml
  Success
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo__Bar)
  $ stop_dune_quiet
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo__Bar)
