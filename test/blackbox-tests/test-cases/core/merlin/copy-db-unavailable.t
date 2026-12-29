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
