Reproduction case for #2499: dune doesn't cleanup stale directories

  $ make_dune_project 2.0

  $ cat >dune <<EOF
  > (data_only_dirs data)
  > (rule
  >  (deps (source_tree data))
  >  (action (with-stdout-to list (system "find data -type f | sort"))))
  > EOF

  $ mkdir -p data/a data/b; touch data/a/x data/b/x

  $ dune build list
  $ cat _build/default/list
  data/a/x
  data/b/x

  $ rm -rf data/b

  $ dune build list
  $ cat _build/default/list
  data/a/x

Removing a subdirectory that hosted an anonymous action cleans up its
`_build/.actions/` directory and invalidates its cached result:

  $ mkdir anon
  $ cat > anon/dune <<'EOF'
  > (rule
  >  (alias run)
  >  (action (bash "echo running-anon")))
  > EOF

  $ dune build @anon/run
  running-anon
  $ dune build @anon/run
  $ test -d _build/.actions/default/anon && echo present
  present

  $ mv anon anon.bak
  $ dune build list
  $ test ! -e _build/.actions/default/anon && echo removed
  removed

Restoring the subdirectory must re-run the anonymous action rather than hitting
a stale cache entry, then cache it again:

  $ mv anon.bak anon
  $ dune build @anon/run
  running-anon
  $ dune build @anon/run
