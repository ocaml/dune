A syntax error while lexing a template string in one file must not leak
accumulated template parts into another sexp file parsed later in the same
dune run.

  $ make_dune_project 3.0

  $ cat >bad.sexp <<'EOF'
  > ("%{read:nonexistent}%{bad")
  > EOF

  $ cat >good.sexp <<'EOF'
  > ("-g")
  > EOF

  $ cat >a.ml <<'EOF'
  > let () = ()
  > EOF

  $ cat >b.ml <<'EOF'
  > let () = ()
  > EOF

  $ cat >dune <<'EOF'
  > (executable (name a) (flags (:include bad.sexp)))
  > (executable (name b) (flags (:include good.sexp)))
  > EOF

  $ dune build -j 1 a.exe b.exe
  File ".merlin-conf/_unknown_", line 1, characters 0-0:
  Error: No rule found for nonexistent
  File "_build/default/bad.sexp", line 1, characters 26-27:
  1 | ("%{read:nonexistent}%{bad")
                                ^
  Error: The character '"' is not allowed inside %{...} forms
  [1]
  $ test -e _build/default/b.exe && echo built-b
  [1]
