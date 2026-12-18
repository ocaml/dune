--ignore-promoted-rules should also ignore the ocamllex and ocamlyacc stanzas in
promote mode, like a promoted rule.

  $ cat > dune-project << EOF
  > (lang dune 3.22)
  > EOF

  $ cat > dune << EOF
  > (ocamllex
  >  (modules lexer)
  >  (mode promote))
  > (ocamlyacc
  >  (modules parser)
  >  (mode promote))
  > EOF

  $ cat > lexer.mll << EOF
  > rule token = parse eof { () }
  > EOF

  $ cat > parser.mly << EOF
  > %token EOF
  > %start main
  > %type <unit> main
  > %%
  > main: EOF { () }
  > EOF

  $ dune build
  $ find . -name '*.ml*' -not -path './_build/*' | sort
  ./lexer.ml
  ./lexer.mll
  ./parser.ml
  ./parser.mli
  ./parser.mly

Remove the promoted files and build again with promoted rules ignored.

  $ rm lexer.ml parser.ml parser.mli
  $ dune build --ignore-promoted-rules
  $ find . -name '*.ml*' -not -path './_build/*' | sort
  ./lexer.ml
  ./lexer.mll
  ./parser.ml
  ./parser.mli
  ./parser.mly
