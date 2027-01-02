Tests for package name and library package-prefix validation across dune files,
META files, pforms, .opam files, CLI flags, and lockdirs.

1. Invalid package prefix in library public_name:

  $ mkdir pub_invalid
  $ cat > pub_invalid/dune-project << EOF
  > (lang dune 3.24)
  > (package (name foo))
  > EOF
  $ touch pub_invalid/a.ml
  $ cat > pub_invalid/dune << EOF
  > (library
  >  (name a)
  >  (public_name 123.a))
  > EOF
  $ dune build --root pub_invalid @check
  Entering directory 'pub_invalid'
  File "dune", line 3, characters 14-19:
  3 |  (public_name 123.a))
                    ^^^^^
  Error: "123.a" is an invalid library name.
  Leaving directory 'pub_invalid'
  [1]

  $ cat > pub_invalid/dune << EOF
  > (library
  >  (name a)
  >  (public_name "foo&bar"))
  > EOF
  $ dune build --root pub_invalid @check
  Entering directory 'pub_invalid'
  File "dune", line 3, characters 14-23:
  3 |  (public_name "foo&bar"))
                    ^^^^^^^^^
  Error: "foo&bar" is an invalid library name.
  Leaving directory 'pub_invalid'
  [1]

Valid dotted library name with a valid package prefix:

  $ cat > pub_invalid/dune << EOF
  > (library
  >  (name a)
  >  (public_name foo.a))
  > EOF
  $ dune build --root pub_invalid @check

2. Invalid library names in (libraries ...), including optional libraries:

  $ mkdir lib_dep_invalid
  $ cat > lib_dep_invalid/dune-project << EOF
  > (lang dune 3.24)
  > EOF
  $ touch lib_dep_invalid/foo.ml
  $ cat > lib_dep_invalid/dune << EOF
  > (library
  >  (name foo)
  >  (libraries 123.bar))
  > EOF
  $ dune build --root lib_dep_invalid @check
  Entering directory 'lib_dep_invalid'
  File "dune", line 3, characters 12-19:
  3 |  (libraries 123.bar))
                  ^^^^^^^
  Error: "123.bar" is an invalid library name.
  Leaving directory 'lib_dep_invalid'
  [1]

  $ cat > lib_dep_invalid/dune << EOF
  > (library
  >  (name foo)
  >  (libraries "foo&bar"))
  > EOF
  $ dune build --root lib_dep_invalid @check
  Entering directory 'lib_dep_invalid'
  File "dune", line 3, characters 12-21:
  3 |  (libraries "foo&bar"))
                  ^^^^^^^^^
  Error: "foo&bar" is an invalid library name.
  Leaving directory 'lib_dep_invalid'
  [1]

  $ cat > lib_dep_invalid/dune << EOF
  > (library
  >  (name foo)
  >  (optional)
  >  (libraries "foo&bar"))
  > EOF
  $ dune build --root lib_dep_invalid @check
  Entering directory 'lib_dep_invalid'
  File "dune", line 4, characters 12-21:
  4 |  (libraries "foo&bar"))
                  ^^^^^^^^^
  Error: "foo&bar" is an invalid library name.
  Leaving directory 'lib_dep_invalid'
  [1]

3. Findlib / META packages in OCAMLPATH:

Create an OCAMLPATH with a valid root package (with a numeric subpackage), a
valid package whose META requires an invalid library name, and invalid root
packages (META.123 and bad&pkg/META):

  $ mkdir -p findlib_dir/goodpkg findlib_dir/badreq "findlib_dir/bad&pkg"
  $ cat > findlib_dir/goodpkg/META << EOF
  > version = "1.0"
  > package "123" (
  >   version = "1.0"
  > )
  > EOF
  $ cat > findlib_dir/badreq/META << EOF
  > version = "1.0"
  > requires = "123"
  > EOF
  $ cat > findlib_dir/META.123 << EOF
  > version = "1.0"
  > EOF
  $ cat > "findlib_dir/bad&pkg/META" << EOF
  > version = "1.0"
  > EOF

A project using goodpkg and goodpkg.123 succeeds even when invalid META entries
exist in OCAMLPATH:

  $ mkdir meta_valid
  $ cat > meta_valid/dune-project << EOF
  > (lang dune 3.24)
  > EOF
  $ touch meta_valid/use_good.ml
  $ cat > meta_valid/dune << EOF
  > (library
  >  (name use_good)
  >  (libraries goodpkg goodpkg.123))
  > EOF
  $ OCAMLPATH="$PWD/findlib_dir" dune build --root meta_valid @check

Depending on an invalid root META package (123 or bad&pkg), or on a META
package whose requires field names an invalid library (123):

  $ mkdir meta_invalid
  $ cat > meta_invalid/dune-project << EOF
  > (lang dune 3.24)
  > EOF
  $ touch meta_invalid/use_bad.ml
  $ cat > meta_invalid/dune << EOF
  > (library
  >  (name use_bad)
  >  (libraries 123))
  > EOF
  $ OCAMLPATH="$PWD/findlib_dir" dune build --root meta_invalid @check
  Entering directory 'meta_invalid'
  File "dune", line 3, characters 12-15:
  3 |  (libraries 123))
                  ^^^
  Error: "123" is an invalid library name.
  Leaving directory 'meta_invalid'
  [1]

  $ cat > meta_invalid/dune << EOF
  > (library
  >  (name use_bad)
  >  (libraries "bad&pkg"))
  > EOF
  $ OCAMLPATH="$PWD/findlib_dir" dune build --root meta_invalid @check
  Entering directory 'meta_invalid'
  File "dune", line 3, characters 12-21:
  3 |  (libraries "bad&pkg"))
                  ^^^^^^^^^
  Error: "bad&pkg" is an invalid library name.
  Leaving directory 'meta_invalid'
  [1]

  $ cat > meta_invalid/dune << EOF
  > (library
  >  (name use_bad)
  >  (libraries badreq))
  > EOF
  $ OCAMLPATH="$PWD/findlib_dir" dune build --root meta_invalid @check
  Entering directory 'meta_invalid'
  Error: "123" is an invalid library name.
  -> required by library "use_bad" in _build/default
  Leaving directory 'meta_invalid'
  [1]

4. Percent forms %{version:...} and %{pkg:...}:

  $ mkdir pforms
  $ cat > pforms/dune-project << EOF
  > (lang dune 3.24)
  > (package (name foo))
  > EOF
  $ cat > pforms/dune << EOF
  > (rule
  >  (alias run)
  >  (action (echo "%{version:123}")))
  > EOF
  $ dune build --root pforms @run
  Entering directory 'pforms'
  File "dune", line 3, characters 16-30:
  3 |  (action (echo "%{version:123}")))
                      ^^^^^^^^^^^^^^
  Error: "123" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: p123 would be a correct package name
  Leaving directory 'pforms'
  [1]

  $ cat > pforms/dune << EOF
  > (rule
  >  (alias run)
  >  (action (echo "%{version:foo&bar}")))
  > EOF
  $ dune build --root pforms @run
  Entering directory 'pforms'
  File "dune", line 3, characters 16-34:
  3 |  (action (echo "%{version:foo&bar}")))
                      ^^^^^^^^^^^^^^^^^^
  Error: "foo&bar" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: foo_bar would be a correct package name
  Leaving directory 'pforms'
  [1]

  $ cat > pforms/dune << EOF
  > (rule
  >  (alias run)
  >  (action (echo "%{version:foo.bar}")))
  > EOF
  $ dune build --root pforms @run
  Entering directory 'pforms'
  File "dune", line 3, characters 16-34:
  3 |  (action (echo "%{version:foo.bar}")))
                      ^^^^^^^^^^^^^^^^^^
  Error: Library names are not allowed in this position. Only package names are
  allowed
  Leaving directory 'pforms'
  [1]

  $ cat > pforms/dune << EOF
  > (rule
  >  (alias run)
  >  (action (echo "%{pkg:123:lib:x}")))
  > EOF
  $ dune build --root pforms @run
  Entering directory 'pforms'
  File "dune", line 3, characters 16-32:
  3 |  (action (echo "%{pkg:123:lib:x}")))
                      ^^^^^^^^^^^^^^^^
  Error: "123" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: p123 would be a correct package name
  Leaving directory 'pforms'
  [1]

5. Invalid .opam filenames (numeric and empty basename):

  $ mkdir opam_numeric
  $ cat > opam_numeric/dune-project << EOF
  > (lang dune 3.24)
  > EOF
  $ touch opam_numeric/123.opam
  $ dune build --root opam_numeric
  Entering directory 'opam_numeric'
  File "123.opam", line 1, characters 0-0:
  Error: "123" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: p123 would be a correct package name
  Leaving directory 'opam_numeric'
  [1]

  $ mkdir opam_empty
  $ cat > opam_empty/dune-project << EOF
  > (lang dune 3.24)
  > EOF
  $ touch opam_empty/.opam
  $ dune build --root opam_empty
  Entering directory 'opam_empty'
  File ".opam", line 1, characters 0-0:
  Error: "" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: p would be a correct package name
  Leaving directory 'opam_empty'
  [1]

6. CLI package selection flags (-p / --only-packages):

  $ mkdir cli_pkg
  $ cat > cli_pkg/dune-project << EOF
  > (lang dune 3.24)
  > (package (name foo) (allow_empty))
  > EOF
  $ (cd cli_pkg && dune build -p 123)
  Usage: dune build [--help] [OPTION]… [TARGET]…
  dune: option '--only-packages': Invalid package name: "123"
  [1]
  $ dune build --root cli_pkg --only-packages "foo&bar"
  Usage: dune build [--help] [OPTION]… [TARGET]…
  dune: option '--only-packages': Invalid package name: "foo&bar"
  [1]

7. Lockdir with a stray invalid *.pkg filename and invalid %{pkg:...} macro:

  $ mkdir -p lockdir_test/dune.lock
  $ cat > lockdir_test/dune-project << EOF
  > (lang dune 3.24)
  > (package (name foo) (allow_empty))
  > EOF
  $ cat > lockdir_test/dune.lock/lock.dune << EOF
  > (lang package 0.1)
  > EOF
  $ cat > lockdir_test/dune.lock/123.pkg << EOF
  > (version 1.0)
  > EOF
  $ cat > lockdir_test/dune.lock/bar.pkg << EOF
  > (version 1.0)
  > (build (run echo %{pkg:123:version}))
  > EOF
  $ dune build --root lockdir_test
  $ dune build --root lockdir_test _build/_private/default/.pkg/bar/target
  Entering directory 'lockdir_test'
  File "dune.lock/bar.pkg", line 2, characters 17-35:
  2 | (build (run echo %{pkg:123:version}))
                       ^^^^^^^^^^^^^^^^^^
  Error: "123" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: p123 would be a correct package name
  Leaving directory 'lockdir_test'
  [1]
