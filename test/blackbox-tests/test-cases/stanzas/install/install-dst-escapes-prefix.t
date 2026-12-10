Destinations in install stanzas that climb above the installation prefix.

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (package
  >  (name foo))
  > (using directory-targets 0.1)
  > (warnings (escaping_paths_in_install_stanza disabled))
  > EOF

  $ touch x

Climbing out of the section directory while staying inside the installation
prefix is allowed:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../x)))
  > EOF
  $ dune build foo.install && grep x _build/default/foo.install
    "_build/install/default/x" {"../../x"}

One more level escapes the installation prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x)))
                    ^^^^^^^^^^
  Error: The destination path ../../../x escapes the installation prefix.
  [1]

Same with a (dirs ...) entry:

  $ cat >dune <<EOF
  > (rule
  >  (target (dir d))
  >  (action (progn (run mkdir d) (run touch d/y))))
  > (install
  >  (section share)
  >  (dirs (d as ../../../d)))
  > EOF
  $ dune build foo.install
  File "dune", line 6, characters 13-23:
  6 |  (dirs (d as ../../../d)))
                   ^^^^^^^^^^
  Error: The destination path ../../../d escapes the installation prefix.
  [1]

Same with a glob prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (glob_files (x with_prefix ../../..))))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 35-43:
  3 |  (files (glob_files (x with_prefix ../../..))))
                                         ^^^^^^^^
  Error: The destination path ../../../x escapes the installation prefix.
  [1]

A source tree can install its contents directly at the prefix root:

  $ mkdir data
  $ touch data/note.txt
  $ cat >dune <<EOF
  > (install
  >  (section lib)
  >  (source_trees (data as ./../..)))
  > EOF
  $ dune build foo.install && grep note.txt _build/default/foo.install
    "_build/install/default/note.txt" {"./../../note.txt"}

A source tree escaping the installation prefix:

  $ cat >dune <<EOF
  > (install
  >  (section lib)
  >  (source_trees (data as ./../../..)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 24-34:
  3 |  (source_trees (data as ./../../..)))
                              ^^^^^^^^^^
  Error: The destination path ./../../.. escapes the installation prefix.
  [1]

Destinations resolving directly to the installation prefix root:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../..)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-19:
  3 |  (files (x as ../..)))
                    ^^^^^
  Error: The destination path ../.. points to the installation prefix root.
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (target (dir d))
  >  (action (progn (run mkdir d) (run touch d/y))))
  > (install
  >  (section share)
  >  (dirs (d as ../..)))
  > EOF
  $ dune build foo.install
  File "dune", line 6, characters 13-18:
  6 |  (dirs (d as ../..)))
                   ^^^^^
  Error: The destination path ../.. points to the installation prefix root.
  [1]

A depth-1 section hits the prefix root with one level and escapes with two:

  $ cat >dune <<EOF
  > (install
  >  (section share_root)
  >  (files (x as ..)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-16:
  3 |  (files (x as ..)))
                    ^^
  Error: The destination path .. points to the installation prefix root.
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section share_root)
  >  (files (x as ../../x)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-21:
  3 |  (files (x as ../../x)))
                    ^^^^^^^
  Error: The destination path ../../x escapes the installation prefix.
  [1]

Climbing into a directory named _build inside the prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../_build/x)))
  > EOF
  $ dune build foo.install

The same destination in the package layout used by (deps (package ...)) and
in the sysroot of a findlib toolchain:

  $ cat >>dune <<EOF
  > (rule
  >  (deps (package foo))
  >  (action (with-stdout-to out (echo ok))))
  > EOF
  $ dune build out
  $ find _build/_private/default/.packages -path '*/_build/x' 2>/dev/null \
  >   | sed 's/[0-9a-f]\{32\}/$DIGEST/'
  _build/_private/default/.packages/$DIGEST/_build/x
  $ mkdir -p etc/findlib.conf.d
  $ touch etc/findlib.conf etc/findlib.conf.d/foo.conf
  $ OCAMLFIND_CONF=$PWD/etc/findlib.conf dune build @install -x foo
  $ grep _build/x _build/default.foo/foo-foo.install
    "_build/install/default.foo/_build/x" {"../../foo-sysroot/_build/x"}

Backslashes are not directory separators on Unix, so this destination is a
single file name inside the section directory:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ..\\..\\..\\x)))
  > EOF
  $ dune build foo.install && grep '\\' _build/default/foo.install
    "_build/install/default/share/foo/..\\..\\..\\x"

With several destinations escaping the prefix, the first one is reported,
also when describing the entries of the package:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x) (x as ../../../y)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x) (x as ../../../y)))
                    ^^^^^^^^^^
  Error: The destination path ../../../x escapes the installation prefix.
  [1]
  $ dune describe package-entries \
  >   | grep -E '\(dst|Error'
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x) (x as ../../../y)))
                    ^^^^^^^^^^
  Error: The destination path ../../../x escapes the installation prefix.
  [1]

Binaries are the direct children of the bin directory. A bin destination
escaping the prefix does not break unrelated targets:

  $ cat >dune <<EOF
  > (install
  >  (section bin)
  >  (files (x as ./../../x)))
  > (rule (with-stdout-to y (echo y)))
  > EOF
  $ dune build y
  $ dune build foo.install
  File "dune", line 3, characters 14-23:
  3 |  (files (x as ./../../x)))
                    ^^^^^^^^^
  Error: The destination path ./../../x escapes the installation prefix.
  [1]

A bin destination leaving and re-entering bin is a binary:

  $ cat >dune <<EOF
  > (install
  >  (section bin)
  >  (files (x as ./../bin/x)))
  > (rule (with-stdout-to y (echo %{bin:x})))
  > EOF
  $ dune build y && cat _build/default/y
  ./x

Site destinations are resolved against the site directory. They may leave it
while staying inside the prefix:

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (using dune_site 0.1)
  > (package
  >  (name foo)
  >  (sites (share data) (share_root root_data)))
  > (warnings (escaping_paths_in_install_stanza disabled))
  > EOF
  $ cat >dune <<EOF
  > (install
  >  (section (site (foo data)))
  >  (files (x as ../../../x)))
  > EOF
  $ dune build foo.install \
  >   && grep '"x"\|/x"' _build/default/foo.install
    "_build/install/default/x" {"../x"}

  $ cat >dune <<EOF
  > (install
  >  (section (site (foo root_data)))
  >  (files (x as ./../../../x)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-26:
  3 |  (files (x as ./../../../x)))
                    ^^^^^^^^^^^^
  Error: The destination path ./../../../x escapes the installation prefix.
  [1]

Internal .. segments and repeated slashes with default warnings:

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (package
  >  (name foo))
  > EOF

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as a/../../../../x)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-29:
  3 |  (files (x as a/../../../../x)))
                    ^^^^^^^^^^^^^^^
  Error: The destination path a/../../../../x escapes the installation prefix.
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as a//../../../../x)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 14-30:
  3 |  (files (x as a//../../../../x)))
                    ^^^^^^^^^^^^^^^^
  Error: The destination path a//../../../../x escapes the installation prefix.
  [1]

The warning for destinations beginning with .. is only given for accepted
destinations, once:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x)))
  > EOF
  $ dune build
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x)))
                    ^^^^^^^^^^
  Error: The destination path ../../../x escapes the installation prefix.
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../x)))
  > EOF
  $ dune build 2>&1 | grep -c Warning
  1

The files of a documentation stanza also check for destinations beginning
with ..:

  $ touch a.mld
  $ cat >dune <<EOF
  > (documentation
  >  (mld_files)
  >  (files (a.mld as ../a.mld)))
  > EOF
  $ dune build foo.install
  File "dune", line 3, characters 18-26:
  3 |  (files (a.mld as ../a.mld)))
                        ^^^^^^^^
  Warning: The destination path ../a.mld begins with .. which will become an
  error in a future version of Dune. Destinations of files in install stanzas
  beginning with .. will be disallowed to prevent a package's installed files
  from escaping that package's install directories.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (escaping_paths_in_install_stanza disabled))
  File "dune", line 3, characters 9-14:
  3 |  (files (a.mld as ../a.mld)))
               ^^^^^
  Error: path outside the workspace: ../a.mld from .
  [1]
