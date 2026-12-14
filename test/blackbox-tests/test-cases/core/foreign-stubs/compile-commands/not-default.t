Compilation database generation is off by default, even with foreign stubs.

  $ make_dune_project 3.23
  $ mkdir nested
  $ echo '(lang dune 3.26)' > nested/dune-project
  $ cat > nested/dune <<'EOF'
  > (library (name foo) (foreign_stubs (language c) (names stub)))
  > EOF
  $ touch nested/foo.ml
  $ echo 'int stub(void) { return 0; }' > nested/stub.c
  $ dune build @check
  $ test ! -f compile_commands.json
  $ dune build compile_commands.json
  Error: Don't know how to build compile_commands.json
  [1]

A nested project cannot opt the workspace in.

  $ make_dune_project 3.26
  $ echo '(generate_compile_commands true)' >> nested/dune-project
  $ dune build @check
  $ test ! -f compile_commands.json

Only the root setting matters. When enabled there, the database includes the
nested project's foreign stubs even if the nested project sets it to false.

  $ echo '(generate_compile_commands true)' >> dune-project
  $ echo '(lang dune 3.26)' > nested/dune-project
  $ echo '(generate_compile_commands false)' >> nested/dune-project
  $ dune build @check
  $ jq -c 'map(.file)' compile_commands.json
  ["stub.c"]

The opt-in requires Dune language 3.26.

  $ make_dune_project 3.25
  $ echo '(generate_compile_commands true)' >> dune-project
  $ dune build @check
  File "dune-project", line 2, characters 0-32:
  2 | (generate_compile_commands true)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'generate_compile_commands' is only available since version 3.26 of
  the dune language. Please update your dune-project file to have (lang dune
  3.26).
  [1]
