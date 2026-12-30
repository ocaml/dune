Lock packages with an empty group in a filter. For opam it is true, so `!()` is
false. Dune does not support it and ignores the whole field.

  $ mkrepo
  $ make_dune_project 3.25
  $ cat >> dune-project <<EOF
  > (package (name x) (allow_empty) (depends foo))
  > EOF
  $ add_mock_repo_if_needed

All the build commands are missing, not only the second one:

  $ mkpkg foo 1 <<EOF
  > build: [
  >   ["echo" "first"]
  >   ["echo" "second"] {!()}
  > ]
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1
  $ cat dune.lock/foo.1.pkg
  (version 1)

A package that is never available can be locked:

  $ mkpkg foo 1 <<EOF
  > available: [!()]
  > EOF
  $ dune pkg lock 2>&1 | head -1
  Solution for dune.lock
