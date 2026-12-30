Lock a package that has a version with the tag `flags:avoid-version`.

  $ mkrepo
  $ make_dune_project 3.25
  $ cat >> dune-project <<EOF
  > (package (name x) (allow_empty) (depends foo))
  > EOF
  $ add_mock_repo_if_needed

  $ mkpkg foo 1 <<EOF
  > EOF
  $ mkpkg foo 2 <<EOF
  > tags: "flags:avoid-version"
  > EOF

Unlike opam, Dune does not read flags from tags, so the solver selects this
version:

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.2

The `flags` field works:

  $ mkpkg foo 2 <<EOF
  > flags: avoid-version
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1
