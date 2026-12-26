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

  $ dune test --root proj $PWD/proj//sub
  running the tests in proj/sub

An external build directory with a trailing separator still localizes paths
inside it:

  $ mkdir -p ext-build
  $ dune test --root proj --build-dir $PWD/ext-build/ $PWD/ext-build/default/sub
  running the tests in proj/sub

A path that leaves an absolute build directory through ".." isn't taken for a
source path, even when the build directory is inside the workspace:

  $ build=$PWD/proj/_build
  $ dune test --root proj --build-dir $build $build/../_build/default/sub
  Entering directory 'proj'
  Error: This path is outside the workspace:
  $TESTCASE_ROOT/proj/_build/../_build/default/sub
  Leaving directory 'proj'
  [1]
