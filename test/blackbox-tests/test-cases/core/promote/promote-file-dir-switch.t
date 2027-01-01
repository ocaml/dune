Switching a `(mode promote)` rule between a file target and a directory target
fails in both directions because `Load_rules.source_paths_to_ignore` partitions
ignored source paths by the new target kind.

  $ make_dune_project 3.24

Start with a promoted file target:

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v1")))
  > EOF
  $ dune build foo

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

CR: Fails with a multiple-rules conflict instead of replacing the promoted file:

  $ dune build foo
  Error: Multiple rules generated for _build/default/foo:
  - file present in source tree
  - dune:1
  Hint: rm -f foo
  [1]

Remove `foo` so the directory target can be promoted, then switch back to a
promoted file target:

  $ rm -f foo
  $ dune build foo
  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (mode promote)
  >  (action (write-file foo "v3")))
  > EOF

CR: Fails with a source-directory conflict and suggests adding `(mode promote)`
even though it is already present:

  $ dune build foo
  File "dune", lines 1-4, characters 0-68:
  1 | (rule
  2 |  (target foo)
  3 |  (mode promote)
  4 |  (action (write-file foo "v3")))
  Error: This rule defines a target "foo" whose name conflicts with a source
  directory in the same directory.
  Hint: If you want Dune to generate and replace "foo", add (mode promote) to
  the rule stanza. Alternatively, you can delete "foo" from the source tree or
  change the rule to generate a different target.
  [1]
