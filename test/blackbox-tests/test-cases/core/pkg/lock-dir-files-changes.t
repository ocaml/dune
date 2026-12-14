Changes to the files of a package in its lock directory rebuild the package
with the new contents: editing a file, adding one and removing the directory.

  $ mkdir test-source
  $ echo "foo from source" > test-source/foo

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source
  >  (copy $PWD/test-source))
  > (build
  >  (system "for f in *; do echo \$f: \$(cat \$f); done"))
  > EOF

  $ make_lockpkg_file test bar <<EOF
  > bar from test.files
  > EOF

  $ build_pkg test
  bar: bar from test.files
  foo: foo from source

Edit a file:

  $ echo "bar edited" > ${source_lock_dir}/test.files/bar
  $ build_pkg test
  bar: bar edited
  foo: foo from source

Add a file:

  $ echo "baz from test.files" > ${source_lock_dir}/test.files/baz
  $ build_pkg test
  bar: bar edited
  baz: baz from test.files
  foo: foo from source

Remove the directory:

  $ rm -r ${source_lock_dir}/test.files
  $ build_pkg test
  foo: foo from source
