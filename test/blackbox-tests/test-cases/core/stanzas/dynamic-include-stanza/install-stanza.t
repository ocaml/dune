An install stanza generated with dynamic_include is ignored. See #13492.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (package (name foo) (allow_empty))
  > EOF

  $ mkdir a b

  $ cat >b/dune <<EOF
  > (dynamic_include ../a/dune.inc)
  > (rule (with-stdout-to x (echo "")))
  > EOF

  $ cat >a/dune <<EOF
  > (copy_files ../dune.inc)
  > EOF

  $ echo hello > b/data.txt

  $ cat >dune.inc <<EOF
  > (install
  >  (section share)
  >  (files data.txt))
  > EOF

The build succeeds, but data.txt is not installed:

  $ dune build b/x @install
  $ grep data.txt _build/default/foo.install
  [1]
