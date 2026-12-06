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
  Entering directory 'proj'
  Error: This path is outside the workspace:
  $TESTCASE_ROOT/project
  Leaving directory 'proj'
  [1]

A doubled separator after the workspace root still names a directory in the
workspace:

  $ dune test --root proj $PWD/proj//sub 2>&1 | sed '/Raised at/q'
  running the tests in proj/sub
