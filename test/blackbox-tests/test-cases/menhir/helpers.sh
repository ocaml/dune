write_menhir_unit_parser_sources() {
  cat >lang/ast.ml <<-'EOF'
	type expr =
	  | Unit
	EOF
  cat >lang/parser.mly <<-'EOF'
	%token EOF
	%start <Ast.expr> expr
	%%
	expr:
	| EOF { Ast.Unit }
	EOF
}

make_menhir_parser_using_dep() {
  mkdir -p parser
  cat > parser/dune <<-'EOF'
	(library
	 (name parser)
	 (libraries dep))
	(menhir (modules grammar))
	EOF
  cat > parser/grammar.mly <<-'EOF'
	%token EOF
	%start <int> main
	%%
	main: EOF { Dep.value }
	EOF
}

write_menhir_merge_into_sources() {
  cat >lang/sub/tokens.mly <<-'EOF'
	%token <char> TOKEN
	%token EOF
	%%
	EOF
  cat >lang/sub/parser.mly <<-'EOF'
	%start <char list> main
	%%
	main:
	| c = TOKEN EOF { [c] }
	| c = TOKEN xs = main  { c :: xs }
	EOF
  cat >lang/sub/dune <<-'EOF'
	(menhir (modules tokens parser) (merge_into both))
	EOF
}
