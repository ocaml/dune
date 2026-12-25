Extra sources given by relative file:// URLs are paths in the workspace.

  $ make_lockdir
  $ echo "this is an extra file" > extra-file
  $ mkdir extra-dir
  $ echo "inside the extra dir" > extra-dir/file

A relative extra source that is a file:

  $ make_lockpkg file <<'EOF'
  > (version 0.0.1)
  > (extra_sources (myfile (fetch (url "file://extra-file"))))
  > (build (system "cat myfile"))
  > EOF
  $ build_pkg file
  File "dune.lock/file.pkg", line 2, characters 35-54:
  2 | (extra_sources (myfile (fetch (url "file://extra-file"))))
                                         ^^^^^^^^^^^^^^^^^^^
  Error: The local extra source extra-file is in the workspace.
  Hint: Use an absolute path to the extra source.
  [1]

A relative extra source that is a directory:

  $ make_lockpkg dir <<'EOF'
  > (version 0.0.1)
  > (extra_sources (mydir (fetch (url "file://extra-dir"))))
  > (build (system "cat mydir/file"))
  > EOF
  $ build_pkg dir
  File "dune.lock/dir.pkg", line 2, characters 34-52:
  2 | (extra_sources (mydir (fetch (url "file://extra-dir"))))
                                        ^^^^^^^^^^^^^^^^^^
  Error: The local extra source extra-dir is in the workspace.
  Hint: Use an absolute path to the extra source.
  [1]
