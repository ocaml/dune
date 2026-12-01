Demonstrate that we can load dynamically generated rules

  $ make_dune_project 3.14

  $ mkdir a b

  $ cat >a/dune <<EOF
  > (rule
  >  (with-stdout-to dune.inc
  >   (echo "(rule (with-stdout-to foo (echo dynamic)))")))
  > EOF

  $ dune build a/dune.inc

  $ cat >b/dune <<EOF
  > (dynamic_include ../a/dune.inc)
  > EOF

  $ dune build b/foo

At the workspace root, (dynamic_include ..) resolves to the build directory
itself. Dune currently raises an internal error while trying to build it.

  $ echo '(dynamic_include ..)' > dune
  $ dune build 2>error.log
  [1]
  $ grep -F 'Path.Local.parent:exn t is root' error.log
    ("Path.Local.parent:exn t is root", { t = "." })
  $ grep -F 'required by ("build-file", In_build_dir ".")' error.log
  -> required by ("build-file", In_build_dir ".")
