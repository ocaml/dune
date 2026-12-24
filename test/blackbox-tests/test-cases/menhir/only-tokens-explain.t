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

  $ dune build lib.cma
  $ ls _build/default/tokens.*
  _build/default/tokens.ml
  _build/default/tokens.mli
  _build/default/tokens.mly
