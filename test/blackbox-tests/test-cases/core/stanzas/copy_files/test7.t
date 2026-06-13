Show that copy_files errors out if no files are found

  $ mkdir -p target foo
  $ make_dune_project 3.17
  $ cat >target/dune <<EOF
  > (copy_files
  >  (files ../foo/*.txt))
  > EOF

  $ dune build
  File "target/dune", line 2, characters 8-20:
  2 |  (files ../foo/*.txt))
              ^^^^^^^^^^^^
  Error: Does not match any files
  [1]

It doesn't error out in older dune lang versions

  $ make_dune_project 3.16

  $ dune build

The files field does not accept dependency glob forms

  $ make_dune_project 3.24
  $ cat >target/dune <<EOF
  > (copy_files (glob_files_rec ../foo/*.txt))
  > EOF

  $ dune build
  File "target/dune", line 1, characters 12-41:
  1 | (copy_files (glob_files_rec ../foo/*.txt))
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The copy_files stanza expects a glob pattern, not the (glob_files_rec
  ...) dependency form.
  Hint: Write the glob pattern directly, for example:
  Hint:   (copy_files (files <glob>))
  Hint: Recursive copying is not supported by copy_files.
  [1]

  $ cat >target/dune <<EOF
  > (copy_files
  >  (files (glob_files ../foo/*.txt)))
  > EOF

  $ dune build
  File "target/dune", line 2, characters 8-33:
  2 |  (files (glob_files ../foo/*.txt)))
              ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The copy_files stanza expects a glob pattern, not the (glob_files ...)
  dependency form.
  Hint: Write the glob pattern directly, for example:
  Hint:   (copy_files (files <glob>))
  [1]
