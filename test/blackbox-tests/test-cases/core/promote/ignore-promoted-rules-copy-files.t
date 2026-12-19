--ignore-promoted-rules and copy_files stanzas in promote mode.
See #10588.

  $ mkdir src
  $ echo hello > src/a.txt
  $ cat >dune <<EOF
  > (copy_files
  >  (files src/a.txt)
  >  (mode promote))
  > EOF

Build once to promote the copy, remove it, then build again with promoted rules
ignored:

  $ check () {
  >   echo "(lang dune $1)" > dune-project
  >   dune build ./a.txt
  >   rm a.txt
  >   dune build --ignore-promoted-rules @all
  >   if test -e a.txt; then echo "a.txt copied"; else echo "a.txt not copied"; fi
  > }

  $ check 3.26
  a.txt not copied

Before 3.26, the copy is made:

  $ check 3.25
  a.txt copied
