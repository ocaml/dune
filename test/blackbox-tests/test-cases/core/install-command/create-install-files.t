Running --create-install-files again replaces the previous staging prefix.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (name foo)
  > (package (name foo) (allow_empty))
  > EOF
  $ dune build -p foo @install
  $ dune install -p foo --create-install-files foo --prefix=$PWD/first
  $ grep '/lib/foo/META' foo.install
    "_destdir$TESTCASE_ROOT/first/lib/foo/META"
  $ dune install -p foo --create-install-files foo --prefix=$PWD/second
  $ grep '/lib/foo/META' foo.install
    "_destdir$TESTCASE_ROOT/second/lib/foo/META"
  $ grep '/first/' foo.install
  [1]
