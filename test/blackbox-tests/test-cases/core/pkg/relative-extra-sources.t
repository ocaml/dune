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
  $ build_pkg file 2>&1 | sed '/Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.External.of_string: relative path given", { t = "extra-file" })
  [1]

A relative extra source that is a directory:

  $ make_lockpkg dir <<'EOF'
  > (version 0.0.1)
  > (extra_sources (mydir (fetch (url "file://extra-dir"))))
  > (build (system "cat mydir/file"))
  > EOF
  $ build_pkg dir 2>&1 | sed '/Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.External.of_string: relative path given", { t = "extra-dir" })
  [1]
