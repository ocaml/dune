pin-depends in a <package>.opam.template file should be respected when the
package is defined in dune-project. See #17009.

  $ add_mock_repo_if_needed
  $ mkrepo
  $ mkpkg bar 0.0.1

  $ mkdir _bar
  $ cat > _bar/bar.opam <<EOF
  > opam-version: "2.0"
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF

  $ cat > foo.opam.template <<EOF
  > pin-depends: [ "bar.1.0.0" "file://$PWD/_bar" ]
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.1.0.0

The template is only part of the opam file when opam files are generated:

  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.0.0.1

Templates inside the opam/ directory:

  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (opam_file_location inside_opam_directory)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ mkdir opam
  $ mv foo.opam.template opam/
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.1.0.0
  $ rm -r opam

The template of a dune project pinned with the (pin) stanza is respected too:

  $ make_project_pinned_to_foo
  $ mkdir _foo
  $ cat > _foo/dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > _foo/foo.opam.template <<EOF
  > pin-depends: [ "bar.1.0.0" "file://$PWD/_bar" ]
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.1.0.0
  - foo.dev

Templates inside the opam/ directory of a pinned project:

  $ cat > _foo/dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (opam_file_location inside_opam_directory)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ mkdir _foo/opam
  $ mv _foo/foo.opam.template _foo/opam/

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.1.0.0
  - foo.dev

  $ rm -r _foo/opam
  $ cat > _foo/dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (package
  >  (name foo)
  >  (allow_empty)
  >  (depends bar))
  > EOF

A template may set opam-version itself:

  $ cat > _foo/foo.opam.template <<EOF
  > opam-version: "2.0"
  > pin-depends: [ "bar.1.0.0" "file://$PWD/_bar" ]
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - bar.1.0.0
  - foo.dev

A malformed template:

  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (package
  >  (name main)
  >  (allow_empty))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  (no dependencies to lock)
  $ cat > main.opam.template <<EOF
  > pin-depends: [ "bar.1.0.0"
  > EOF

It breaks the build:

  $ dune build
  File "$TESTCASE_ROOT/main.opam.template", line 2, characters 0-0:
  Error: unable to parse opam file
  Parse error
  [1]

And locking:

  $ dune_pkg_lock_normalized
  File "$TESTCASE_ROOT/main.opam.template", line 2, characters 0-0:
  Error: unable to parse opam file
  Parse error
  [1]
