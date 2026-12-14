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

  $ dune build --root src b.install 2>&1 | sed '/^Raised at/,$d'
  Entering directory 'src'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/src/share/b/../../../y"
     })
  [1]
  $ dune build --root src @b/lookup
  Entering directory 'src'
  Error: path outside the workspace: ../../../y from .
  -> required by %{pkg:b:share:w} at b/dune:7
  -> required by alias b/lookup in b/dune:5
  Leaving directory 'src'
  [1]

Package b's bad destination blocks the .install file of package a:

  $ dune build --root src a.install 2>&1 | sed '/^Raised at/,$d'
  Entering directory 'src'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/src/share/b/../../../y"
     })
  [1]

But not its dune-package file, nor looking up z:

  $ dune build --root src _build/default/a.dune-package
  $ dune build --root src @a/lookup
  Entering directory 'src'
  Error: path outside the workspace: ../../lib/a/y from .
  -> required by %{pkg:a:share:z} at a/dune:7
  -> required by alias a/lookup in a/dune:5
  Leaving directory 'src'
  [1]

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
  Entering directory 'consumer'
  Error: path outside the workspace: ../../lib/a/y from .
  -> required by %{pkg:a:share:z} at dune:3
  -> required by alias lookup in dune:1
  Leaving directory 'consumer'
  [1]
  $ dune build --root consumer @deps
  Entering directory 'consumer'
  Error: path outside the workspace: ../../lib/a/y from .
  -> required by alias deps in dune:4
  Leaving directory 'consumer'
  [1]
