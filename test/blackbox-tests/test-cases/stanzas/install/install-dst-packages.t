Install destinations in a project with several packages, and lookups of the
installed files of a package by section.

Package a installs z, and y in a destination that leaves the share section
while staying inside the installation prefix. Package b has a destination
escaping the prefix:

  $ mkdir -p src/a src/b prefix consumer
  $ cat >src/dune-project <<EOF
  > (lang dune 3.24)
  > (package (name a))
  > (package (name b))
  > (warnings (escaping_paths_in_install_stanza disabled))
  > EOF
  $ cat >src/a/dune <<EOF
  > (install
  >  (package a)
  >  (section share)
  >  (files (y as ../../lib/a/y) z))
  > (rule
  >  (alias lookup)
  >  (action (echo "%{pkg:a:share:z}\n")))
  > EOF
  $ cat >src/b/dune <<EOF
  > (install
  >  (package b)
  >  (section share)
  >  (files w (y as ../../../y)))
  > (rule
  >  (alias lookup)
  >  (action (echo "%{pkg:b:share:w}\n")))
  > EOF
  $ touch src/a/y src/a/z src/b/w src/b/y

Building package b, or looking up one of its files, reports its bad
destination:

  $ dune build --root src b.install
  Entering directory 'src'
  File "b/dune", line 4, characters 16-26:
  4 |  (files w (y as ../../../y)))
                      ^^^^^^^^^^
  Error: The destination path ../../../y escapes the installation prefix.
  Leaving directory 'src'
  [1]
  $ dune build --root src @b/lookup
  Entering directory 'src'
  File "b/dune", line 4, characters 16-26:
  4 |  (files w (y as ../../../y)))
                      ^^^^^^^^^^
  Error: The destination path ../../../y escapes the installation prefix.
  Leaving directory 'src'
  [1]

Package b's bad destination blocks the .install file of package a:

  $ dune build --root src a.install
  Entering directory 'src'
  File "b/dune", line 4, characters 16-26:
  4 |  (files w (y as ../../../y)))
                      ^^^^^^^^^^
  Error: The destination path ../../../y escapes the installation prefix.
  Leaving directory 'src'
  [1]

But not its dune-package file, nor looking up z:

  $ dune build --root src _build/default/a.dune-package
  $ dune build --root src @a/lookup
  ./z

Installing package a and looking up z from another project:

  $ (cd src && dune build -p a @install)
  $ dune install --root src --prefix $PWD/prefix a
  $ grep '(files' prefix/lib/a/dune-package
  (files (lib (META dune-package)) (share (../../lib/a/y z)))

  $ cat >consumer/dune-project <<EOF
  > (lang dune 3.24)
  > EOF
  $ cat >consumer/dune <<EOF
  > (rule
  >  (alias lookup)
  >  (action (echo "%{pkg:a:share:z}\n")))
  > (rule
  >  (alias deps)
  >  (deps (package a))
  >  (action (echo "ok\n")))
  > EOF
  $ export OCAMLPATH=$PWD/prefix/lib/:$OCAMLPATH
  $ dune build --root consumer @lookup
  $TESTCASE_ROOT/prefix/share/a/z
  $ dune build --root consumer @deps
  ok
