Cram should rewrite the physical test directory when _build is a symlink.

  $ make_dune_project 3.20
  $ mkdir _real_build
  $ ln -s _real_build _build
  $ cat > test.t <<'EOF'
  >   $ pwd -P
  >   $TESTCASE_ROOT
  > EOF

CR: The physical path leaks into the test output.

  $ dune runtest --cache=disabled 2>&1 | censor
  File "test.t", line 1, characters 0-0:
  --- test.t
  +++ test.t.corrected
  @@ -1,2 +1,2 @@
     $ pwd -P
  -  $TESTCASE_ROOT
  +  $TESTCASE_ROOT/_real_build/.sandbox/$DIGEST/default
  [1]
