Combining `(targets (dir foo))` with `(mode fallback)` succeeds in a directory
with no source files, then crashes with an internal `Code_error` as soon as an
unrelated source file is added to that directory.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (subdir sub
  >  (rule
  >   (targets (dir foo))
  >   (mode fallback)
  >   (action
  >    (bash
  >     "\| mkdir foo
  >     "\| echo x > foo/a
  >    ))))
  > EOF

  $ dune build sub/foo
  $ cat _build/default/sub/foo/a
  x

Adding an unrelated source file in `sub/` triggers `add_non_fallback_rules`
which crashes with an internal `Code_error`:

  $ mkdir sub
  $ echo unrelated > sub/other.txt

CR: Crashes with an internal `Code_error` instead of either rejecting the rule
stanza or handling directory targets in fallback mode:

  $ dune build sub/foo 2>&1 | grep -E 'Internal error!|Unexpected directory target in a Fallback rule'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Unexpected directory target in a Fallback rule",
  [1]
