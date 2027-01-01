Switching a `(mode promote)` rule between a file target and a directory target
works in both directions.

  $ make_dune_project 3.24

Start with a promoted file target:

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v1")))
  > EOF
  $ dune build foo
  $ cat foo
  v1

Switch to a promoted directory target with the same name:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir foo))
  >  (mode promote)
  >  (action
  >   (bash
  >    "\| mkdir foo
  >    "\| echo v2 > foo/a
  >   )))
  > EOF
  $ dune build foo
  $ cat foo/a
  v2

Switch back to a promoted file target:

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v3")))
  > EOF
  $ dune build foo
  $ cat foo
  v3
