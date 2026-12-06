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

Edits to a nested ``.gitignore`` should change which files a glob sees.

  $ make_dune_project 3.26
  $ echo '(gitignore enable)' >> dune-project
  $ touch test/.gitignore
  $ echo drop > test/drop.txt
  $ echo keep > test/keep.txt
  $ cat >test/dune <<'EOF'
  > (rule
  >  (deps (glob_files *.txt))
  >  (action (with-stdout-to files (cat %{deps}))))
  > EOF

  $ start_dune
  $ build test/files
  Success
  $ cat _build/default/test/files
  drop
  keep

The default ``/.git`` watch exclusion also matches ``test/.gitignore``.
Editing it in place leaves the watch build using the old ignore rules.

  $ echo drop.txt > test/.gitignore
  $ build test/files
  Success
  $ cat _build/default/test/files
  drop
  keep
  $ stop_dune_quiet

A fresh build picks up the edit and drops the ignored file from the output.

  $ dune build test/files
  $ cat _build/default/test/files
  keep
