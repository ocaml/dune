Removing a stale target entry from Rule_cache must not delete live rule or
digest entries that previously shared a multi-target rule with it.

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (targets a b)
  >  (action (bash "echo running-v1; echo a > a; echo b > b")))
  > EOF

  $ dune build a b
  running-v1

Split the rule so b becomes a source file and the rule produces only a:

  $ echo src-b > b
  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (action (bash "echo running-v2; echo a > a")))
  > EOF

  $ dune build a
  running-v2

Copying source file b removes the stale digest entry for b; it must not evict
the live rule/digest entries for a:

  $ dune build b
  $ dune build a

The same invariant must hold for a split multi-directory-target rule whose head
directory is rebuilt with a different file before a stale sibling file in the
other directory is cleaned up:

  $ cat > dune-project <<'EOF'
  > (lang dune 3.0)
  > (using directory-targets 0.1)
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir d1) (dir d2))
  >  (action
  >   (bash "echo running-dir-v1; mkdir -p d1 d2; echo 1 > d1/f1; echo 2 > d2/f2")))
  > EOF

  $ dune build d1 d2
  running-dir-v1

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir d1))
  >  (action
  >   (bash "echo running-dir-v2; mkdir -p d1; echo 2 > d1/f_new")))
  > EOF
  $ mkdir d2
  $ cat > d2/dune <<'EOF'
  > (rule
  >  (target g)
  >  (action (write-file g g)))
  > EOF

  $ dune build d1
  running-dir-v2

  $ dune build d2/g
  $ dune build d1
