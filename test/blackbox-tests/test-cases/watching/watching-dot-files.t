Test what happens in watch mode when we depend on dot files

  $ echo '(lang dune 3.0)' > dune-project
  $ cat > dune <<EOF
  > (rule
  >  (targets y)
  >  (deps .x)
  >  (action (system "cat .x > y")))
  > EOF

  $ start_dune

  $ echo 1 > .x
  $ build y
  Success
  $ cat _build/default/y
  1

  $ echo 2 > .x
  $ build y
  Success
  $ cat _build/default/y
  2

  $ stop_dune_quiet

Same but in a sub-directory (the exclude regexp used to be sensitive to that):

  $ mkdir test
  $ mv dune test/dune

  $ start_dune

  $ echo 1 > test/.x
  $ build test/y
  Success
  $ cat _build/default/test/y
  1

  $ echo 2 > test/.x
  $ build test/y
  Success
  $ cat _build/default/test/y
  2

  $ stop_dune_quiet

Files starting with ``.git`` in a sub-directory (such as ``.gitignore``) are
currently dropped by the default ``/.git`` watch exclusion:

  $ cat > test/dune <<EOF
  > (rule
  >  (targets y)
  >  (deps .gitignore)
  >  (action (system "cat .gitignore > y")))
  > EOF

  $ start_dune

  $ echo 1 > test/.gitignore
  $ build test/y
  Success
  $ cat _build/default/test/y
  1

  $ echo 2 > test/.gitignore
  $ build test/y
  Success
  $ cat _build/default/test/y
  1

  $ stop_dune_quiet
