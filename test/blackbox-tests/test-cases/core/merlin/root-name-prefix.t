Merlin makes absolute paths relative to the workspace by dropping the workspace
root from the front. Only whole directory names should be dropped.

  $ mkdir proj project
  $ cat > proj/dune-project <<EOF
  > (lang dune 3.25)
  > EOF
  $ cat > proj/dune <<EOF
  > (library
  >  (name foo))
  > EOF
  $ touch proj/foo.ml project/foo.ml
  $ SIBLING=$PWD/project
  $ cd proj
  $ dune build @check

A directory next to the workspace whose name starts with the workspace's name
is outside the workspace:

  $ dune ocaml merlin dump-config "$SIBLING"
  Path $TESTCASE_ROOT/project is not in dune workspace ($TESTCASE_ROOT/proj).

  $ dune ocaml dump-dot-merlin "$SIBLING"
  Path $TESTCASE_ROOT/project is not in dune workspace ($TESTCASE_ROOT/proj).

  $ query_ocaml_merlin_pp "$SIBLING/foo.ml"
  ((ERROR "Path $TESTCASE_ROOT/project/foo.ml is not in dune workspace ($TESTCASE_ROOT/proj)."))
