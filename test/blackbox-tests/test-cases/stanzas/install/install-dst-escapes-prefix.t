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

Resolving directly to the installation prefix root is rejected:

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

A depth-1 section escapes with two levels and hits the root with one:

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

Climbing into a directory named _build inside the prefix works:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../_build/x)))
  > EOF
  $ dune build foo.install && grep _build/x _build/default/foo.install
    "_build/install/default/_build/x" {"../../_build/x"}

Internal .. segments and repeated slashes are caught even with default warnings:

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
