An install stanza generated with dynamic_include is rejected, since it would
not be installed. See #13492.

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

  $ dune build b/x @install
  File "_build/default/a/dune.inc", line 2, characters 10-15:
  2 |  (section share)
                ^^^^^
  Error: install stanzas cannot be generated dynamically
  [1]
