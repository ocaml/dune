Verify that source file copy cache entries invalidated by stale-subtree removal
do not resurrect after saving and reloading the workspace cache.

  $ make_dune_project 3.20

  $ mkdir sub
  $ echo hello > sub/a.txt
  $ cat > dune <<'EOF'
  > (rule
  >  (target out)
  >  (deps sub/a.txt)
  >  (action (copy sub/a.txt out)))
  > 
  > (rule
  >  (target out2)
  >  (deps sub/a.txt)
  >  (action (copy sub/a.txt out2)))
  > 
  > (rule
  >  (target other)
  >  (action (write-file other ok)))
  > EOF

Build `out` so `_build/default/sub/a.txt` is cached in `source_file_copies`.

  $ dune build out
  $ cat _build/default/out
  hello

Move `sub` away and build `other`, causing Dune to remove the stale
`_build/default/sub` subtree and compact/dump `_build/.db`.

  $ mv sub sub.bak
  $ dune build other
  $ test ! -e _build/default/sub && echo removed
  removed

Move `sub` back (preserving `sub/a.txt`'s stat metadata) and build `out2`.
Dune must re-copy `sub/a.txt` instead of hitting a stale cache entry.

  $ mv sub.bak sub
  $ dune build out2
  $ cat _build/default/out2
  hello
