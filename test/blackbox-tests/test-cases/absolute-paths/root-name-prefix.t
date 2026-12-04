Absolute paths are made relative to the workspace by dropping the workspace
root from the front. Only whole directory names should be dropped.

  $ mkdir -p proj/ect proj/sub project
  $ cat > proj/dune-project <<EOF
  > (lang dune 3.25)
  > EOF
  $ cat > proj/ect/dune <<EOF
  > (rule
  >  (alias runtest)
  >  (action
  >   (echo "running the tests in proj/ect\n")))
  > EOF
  $ cat > proj/sub/dune <<EOF
  > (rule
  >  (alias runtest)
  >  (action
  >   (echo "running the tests in proj/sub\n")))
  > EOF

A directory next to the workspace whose name starts with the workspace's
name is outside the workspace:

  $ dune test --root proj $PWD/project
  running the tests in proj/ect

A doubled separator after the workspace root still names a directory in the
workspace:

  $ dune test --root proj $PWD/proj//sub 2>&1 | sed '/Raised at/q'
  Entering directory 'proj'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Local.relative: received absolute path", { t = "."; path = "/sub" })
  Raised at Stdune__Code_error.raise in file
  [1]
