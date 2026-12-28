An unreadable Merlin database must not prevent unrelated rules from building.

  $ make_dune_project 3.25
  $ mkdir -p _build/.copy-db
  $ echo '(rule (action (write-file out ok)))' > dune
  $ dune build out
