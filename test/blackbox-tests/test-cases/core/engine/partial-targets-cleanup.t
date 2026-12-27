When a rule fails during target examination (Step V) or sandboxed target
validation, partial targets must not be left behind in _build.

1. Unsandboxed multi-target rule that produces only one of two targets:

  $ make_dune_project 3.24
  $ cat > dune <<'EOF'
  > (rule
  >  (targets a b)
  >  (action (bash "echo partial > a")))
  > (rule
  >  (targets s (dir d))
  >  (deps (sandbox always))
  >  (action (bash "echo partial > s && mkdir d")))
  > EOF

  $ dune build a b
  File "dune", lines 1-3, characters 0-57:
  1 | (rule
  2 |  (targets a b)
  3 |  (action (bash "echo partial > a")))
  Error: Rule failed to generate the following targets:
  - b
  [1]
  $ test -e _build/default/a && echo leaked || echo clean
  leaked

2. Sandboxed rule that produces a file target and an empty directory target:

  $ dune build s
  File "dune", lines 4-7, characters 0-99:
  4 | (rule
  5 |  (targets s (dir d))
  6 |  (deps (sandbox always))
  7 |  (action (bash "echo partial > s && mkdir d")))
  Error: Rule produced directory "d" that contains no files nor non-empty
  subdirectories
  [1]
  $ test -e _build/default/s && echo leaked || echo clean
  leaked
  $ test -e _build/default/d && echo leaked || echo clean
  leaked
