`dune clean` should remove empty directories created by
`(mode (promote (until-clean)))` directory targets, while leaving directories
that still contain untracked files intact.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir d))
  >  (mode (promote (until-clean)))
  >  (action
  >   (bash
  >    "\| mkdir -p d/sub
  >    "\| echo hello > d/x
  >    "\| echo nested > d/sub/y
  >   )))
  > 
  > (rule
  >  (targets (dir keep))
  >  (mode (promote (until-clean)))
  >  (action
  >   (bash
  >    "\| mkdir keep
  >    "\| echo gen > keep/gen
  >   )))
  > EOF

  $ dune build d keep
  $ echo user > keep/user
  $ dune clean

CR: Empty promoted directories `d/sub` and `d` should be removed:

  $ test -e d/x && echo present || echo cleaned
  cleaned
  $ test -e d/sub/y && echo present || echo cleaned
  cleaned
  $ test -d d/sub && echo leaked || echo cleaned
  leaked
  $ test -d d && echo leaked || echo cleaned
  leaked

The directory with an untracked user file is preserved while its promoted file
is cleaned:

  $ test -e keep/gen && echo present || echo cleaned
  cleaned
  $ cat keep/user
  user
