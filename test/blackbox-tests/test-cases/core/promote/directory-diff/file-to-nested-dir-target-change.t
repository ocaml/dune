Changing a diffed target from a file to a directory containing a nested file
crashes `Diff_promotion.register_intermediate` with `ENOTDIR` because the
previous promoted file remains in `_build/.promotion-staging/expected`.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (target actual)
  >  (action (write-file actual "v1\n")))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff expected actual)))
  > EOF

  $ dune build @runtest > /dev/null 2>&1 || true
  $ dune promote
  Promoting _build/default/actual to expected.

Replace `actual` with a directory target producing a nested file `actual/sub/a`:

  $ rm expected
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir actual))
  >  (action
  >   (bash
  >    "\| mkdir -p actual/sub
  >    "\| echo v2 > actual/sub/a
  >   )))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff expected actual)))
  > EOF

CR: Staging `expected/sub/a` crashes with `Not a directory`:

  $ dune build @runtest
  File "expected/sub/a", line 1, characters 0-0:
  --- expected/sub/a
  +++ actual/sub/a
  @@ -0,0 +1 @@
  +v2
  File "dune", lines 9-11, characters 0-56:
   9 | (rule
  10 |  (alias runtest)
  11 |  (action (diff expected actual)))
  Error: mkdir(_build/.promotion-staging/expected/sub): Not a directory
  [1]
