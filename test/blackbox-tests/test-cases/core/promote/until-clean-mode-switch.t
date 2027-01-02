Switching rules between `(mode promote)` and `(mode (promote (until-clean)))`
without changing file contents should update which files `dune clean` removes.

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
  > EOF

  $ dune build a b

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
  > EOF

  $ dune build a b
  $ dune clean

CR: `a` should be cleaned and `b` should be kept:

  $ test -e a && echo present || echo cleaned
  present
  $ test -e b && echo kept || echo deleted
  deleted
