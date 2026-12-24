Menhir writes no .conflicts file with --only-tokens, so the default --explain
of menhir 3.0 should not expect one. See #10732.

  $ make_menhir_project 3.13 3.0
  $ cat > dune <<'EOF'
  > (menhir
  >  (modules tokens)
  >  (flags --only-tokens))
  > (library
  >  (name lib))
  > EOF
  $ cat > tokens.mly <<'EOF'
  > %token EOF
  > %%
  > EOF

The build fails waiting for the file:

  $ dune build lib.cma
  File "dune", lines 1-3, characters 0-49:
  1 | (menhir
  2 |  (modules tokens)
  3 |  (flags --only-tokens))
  Error: Rule failed to generate the following targets:
  - tokens.conflicts
  [1]
