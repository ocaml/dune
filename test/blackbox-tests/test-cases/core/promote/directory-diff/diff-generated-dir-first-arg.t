`(diff a b)` depends on `a` when `a` is a generated directory target.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir a
  >    "\| echo v1 > a/x
  >   )))
  > 
  > (rule
  >  (targets (dir b))
  >  (action
  >   (bash
  >    "\| mkdir b
  >    "\| echo v1 > b/x
  >   )))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff a b)))
  > EOF

  $ dune build @runtest
