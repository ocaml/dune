A lock directory which does not exist in the source tree:

  $ mkdir project

  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (build (run echo foo))
  > (version 1.0.0)
  > EOF

  $ cat >dune-workspace <<EOF
  > (lang dune 3.13)
  > (lock_dir (path $PWD/dune.lock))
  > EOF

  $ build_pkg foo
  foo
