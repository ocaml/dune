Cram supports different kinds of tests.

For any kind of test to work, the following has to be put in dune-project:

  $ cat > dune-project << EOF
  > (lang dune 2.7)
  > (cram enable)
  > EOF

Tests can be in a single file.

  $ mkdir file
  $ cat > file/file.t << EOF
  >   $ echo File test
  > EOF

  $ dune runtest file
  File "file/file.t", line 1, characters 0-0:
  --- file/file.t
  +++ file/file.t.corrected
  @@ -1 +1,2 @@
     $ echo File test
  +  File test
  [1]

  $ dune promote file/file.t
  Promoting _build/default/file/file.t.corrected to file/file.t.

  $ cat file/file.t
    $ echo File test
    File test

  $ dune runtest file

They can be in a test directory. In this case, a run.t file must be present. All
other files are visible within the test.

  $ mkdir -p dir/dir.t
  $ echo "Contents of file a" > dir/dir.t/a
  $ cat > dir/dir.t/run.t << EOF
  >   $ echo Dir test
  >   $ cat a
  > EOF

  $ dune runtest dir
  File "dir/dir.t/run.t", line 1, characters 0-0:
  --- dir/dir.t/run.t
  +++ dir/dir.t/run.t.corrected
  @@ -1,2 +1,4 @@
     $ echo Dir test
  +  Dir test
     $ cat a
  +  Contents of file a
  [1]

  $ dune promote dir/dir.t/run.t
  Promoting _build/default/dir/dir.t/run.t.corrected to dir/dir.t/run.t.

  $ cat dir/dir.t/run.t
    $ echo Dir test
    Dir test
    $ cat a
    Contents of file a

  $ dune runtest dir

If there is no run.t file, an error message is displayed.

  $ mkdir -p dir-no-run/dir.t
  $ echo "Contents of file a" > dir-no-run/dir.t/a
  $ dune runtest dir-no-run
  File "dir-no-run/dir.t", line 1, characters 0-0:
  Error: Cram test directory dir-no-run/dir.t does not contain a run.t file.
  [1]
  $ dune runtest dir-no-run/dir.t
  File "dir-no-run/dir.t", line 1, characters 0-0:
  Error: Cram test directory dir-no-run/dir.t does not contain a run.t file.
  [1]

However, if the directory is empty, this check is skipped. (git can leave such
empty directories)

  $ mkdir -p dir-empty/dir.t
  $ dune runtest dir-empty

A dune file next to run.t is test data. Dune warns about it since 3.27.

  $ echo '(cram (deps %{bin:foo}))' > dir/dir.t/dune
  $ cat >> dir/dir.t/run.t << EOF
  >   $ cat dune
  >   (cram (deps %{bin:foo}))
  > EOF
  $ make_dune_project 3.26
  $ dune runtest dir/dir.t
  $ echo '(warnings (dune_file_in_cram_test disabled))' >> dune-project
  $ dune runtest dir/dir.t
  File "dune-project", line 2, characters 10-43:
  2 | (warnings (dune_file_in_cram_test disabled))
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'dune_file_in_cram_test' is only available since version 3.27 of the
  dune language. Please update your dune-project file to have (lang dune 3.27).
  [1]

  $ mkdir dir/plain.t
  $ touch dir/plain.t/run.t
  $ make_dune_project 3.27
  $ dune runtest dir/dir.t
  File "dir/dir.t/dune", line 1, characters 0-0:
  Warning: Dune treats this dune file as test data and ignores its stanzas.
  Hint: Put the cram stanza in the parent directory's dune file.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (dune_file_in_cram_test disabled))

  $ echo '(warnings (dune_file_in_cram_test disabled))' >> dune-project
  $ dune runtest dir/dir.t

Dune only recognizes dune-file when enabled. It then takes precedence over dune.

  $ make_dune_project 3.27
  $ mkdir -p alt/test.t
  $ touch alt/test.t/run.t alt/test.t/dune-file
  $ dune runtest alt
  $ echo '(accept_alternative_dune_file_name)' >> dune-project
  $ dune runtest alt
  File "alt/test.t/dune-file", line 1, characters 0-0:
  Warning: Dune treats this dune file as test data and ignores its stanzas.
  Hint: Put the cram stanza in the parent directory's dune file.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (dune_file_in_cram_test disabled))
  $ touch alt/test.t/dune
  $ dune runtest alt
  File "alt/test.t/dune-file", line 1, characters 0-0:
  Warning: Dune treats this dune file as test data and ignores its stanzas.
  Hint: Put the cram stanza in the parent directory's dune file.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (dune_file_in_cram_test disabled))
