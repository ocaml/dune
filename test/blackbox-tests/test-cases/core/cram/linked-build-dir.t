Cram should rewrite the physical test directory when _build is a symlink.

  $ make_dune_project 3.20
  $ mkdir _real_build
  $ ln -s _real_build _build
  $ cat > test.t <<'EOF'
  >   $ pwd -P
  >   $TESTCASE_ROOT
  > EOF

  $ dune runtest
