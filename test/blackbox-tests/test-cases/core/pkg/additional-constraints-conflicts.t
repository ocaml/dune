Workspace (constraints ...) must not be ANDed into package conflicts: formulas
(which get negated by OpamFormula.neg, letting conflicting packages be selected
together).

  $ mkrepo
  $ mkpkg foo 2.0.0
  $ mkpkg bar 1.0.0
  $ mkpkg p 1.0.0 <<'EOF'
  > conflicts: [ "foo" "bar" ]
  > EOF

  $ cat >dune-workspace <<EOF
  > (lang dune 3.18)
  > (lock_dir
  >  (constraints (foo (>= 2.0.0)))
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF

  $ solve_project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends p bar))
  > EOF
  Solution for dune.lock:
  - bar.1.0.0
  - p.1.0.0
