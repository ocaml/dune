`Target_promotion.To_delete` does not reconcile `.to-delete-in-source-tree`
when switching rules between `(mode promote)` and `(mode (promote (until-clean)))`,
and does not clean up empty directories left by `until-clean` directory targets.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (mode promote)
  >  (action (write-file a "hello")))
  > 
  > (rule
  >  (target b)
  >  (mode (promote (until-clean)))
  >  (action (write-file b "hello")))
  > 
  > (rule
  >  (targets (dir d))
  >  (mode (promote (until-clean)))
  >  (action
  >   (bash
  >    "\| mkdir d
  >    "\| echo hello > d/x
  >   )))
  > EOF

  $ dune build a b d

Swap `a` to `(promote (until-clean))` and `b` to permanent `(mode promote)`:

  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (mode (promote (until-clean)))
  >  (action (write-file a "hello")))
  > 
  > (rule
  >  (target b)
  >  (mode promote)
  >  (action (write-file b "hello")))
  > 
  > (rule
  >  (targets (dir d))
  >  (mode (promote (until-clean)))
  >  (action
  >   (bash
  >    "\| mkdir d
  >    "\| echo hello > d/x
  >   )))
  > EOF

  $ dune build a b d
  $ dune clean

CR: `a` should be cleaned, `b` should be kept, and empty directory `d/` should
be removed:

  $ test -e a && echo present || echo cleaned
  present
  $ test -e b && echo kept || echo deleted
  deleted
  $ test -d d && echo leaked || echo cleaned
  leaked
