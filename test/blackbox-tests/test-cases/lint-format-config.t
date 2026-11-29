Correction formatting must use the configuration beside the source file, even
when include_subdirs puts the library stanza in a parent directory. Use real
OCamlFormat and a lint PPX that replaces integer addition with 42.

  $ make_dune_project 3.26
  $ echo '(format_generated_corrections true)' >> dune-project
  $ cp -RL lint.t/correct_static_add .
  $ mkdir -p lib/subdir
  $ cat > lib/dune <<'EOF'
  > (include_subdirs unqualified)
  > (library
  >  (name test)
  >  (lint (pps correct_static_add)))
  > EOF
  $ echo 'profile = conventional' > .ocamlformat
  $ echo 'disable = true' > lib/subdir/.ocamlformat
  $ echo 'let   answer=1+2' > lib/subdir/add.ml

The root config enables formatting, but the source's config disables it. The
correction should therefore retain the original spacing: "let   answer=42".
BUG: the nested config is missing from the sandbox and the correction is formatted
using only the root config.

  $ dune build @lib/lint
  File "lib/subdir/add.ml", line 1, characters 0-0:
  --- lib/subdir/add.ml
  +++ lib/subdir/add.ml.lint-corrected
  @@ -1 +1 @@
  -let   answer=1+2
  +let answer = 42
  [1]

Change only the nested config to enable formatting. Now the formatted correction
is expected, and can be promoted to the original source file.

  $ echo 'disable = false' > lib/subdir/.ocamlformat
  $ dune build @lib/lint --auto-promote
  File "lib/subdir/add.ml", line 1, characters 0-0:
  --- lib/subdir/add.ml
  +++ lib/subdir/add.ml.lint-corrected
  @@ -1 +1 @@
  -let   answer=1+2
  +let answer = 42
  Promoting _build/default/lib/subdir/add.ml.lint-corrected to
    lib/subdir/add.ml.
  [1]
  $ cat lib/subdir/add.ml
  let answer = 42
