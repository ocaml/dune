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
  running-v2
