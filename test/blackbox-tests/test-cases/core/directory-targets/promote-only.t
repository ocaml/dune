Reproduce `(mode (promote (only <glob>)))` issues on directory targets.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (mode (promote (only *.txt)))
  >  (action
  >   (bash
  >    "\| mkdir -p out/only-log out/mixed
  >    "\| echo keep > out/mixed/keep.txt
  >    "\| echo skip > out/mixed/skip.log
  >    "\| echo skip > out/only-log/skip.log
  >   )))
  > EOF

CR: `Target_promotion.promote` creates empty `out/only-log` in the source tree
even though none of its files match `(only *.txt)`, and then on stale-file
cleanup checks `Targets.Produced.mem` without applying the `only` predicate:

  $ dune build out
  $ find out | sort
  out
  out/mixed
  out/mixed/keep.txt
  out/only-log

Now switch the rule to stop producing `out/mixed/keep.txt` and also verify what
happens if a hand-written unselected file `out/mixed/skip.log` already exists
in the source tree:

  $ echo manual > out/mixed/skip.log
  $ echo manual-extra > out/mixed/extra.log
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (mode (promote (only *.txt)))
  >  (action
  >   (bash
  >    "\| mkdir -p out/mixed
  >    "\| echo keep2 > out/mixed/keep2.txt
  >    "\| echo skip > out/mixed/skip.log
  >   )))
  > EOF

  $ dune build out
  $ find out | sort
  out
  out/mixed
  out/mixed/keep2.txt
  out/mixed/skip.log
