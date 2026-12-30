Lock packages whose opam files use old or unusual syntax that opam accepts.

  $ mkrepo
  $ make_dune_project 3.25
  $ cat >> dune-project <<EOF
  > (package (name x) (allow_empty) (depends foo))
  > EOF
  $ add_mock_repo_if_needed

The `archive` field is an old name of `src`. BUG: the source is missing:

  $ mkpkg foo 1 <<EOF
  > url {
  >   archive: "https://example.com/foo.tar.gz"
  >   checksum: "md5=d41d8cd98f00b204e9800998ecf8427e"
  > }
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1
  $ cat dune.lock/foo.1.pkg
  (version 1)

An empty group in a filter is true, so `!()` is false. BUG: all the build
commands are missing, not only the second one:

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

BUG: a package that is never available can be locked:

  $ mkpkg foo 1 <<EOF
  > available: [!()]
  > EOF
  $ dune pkg lock 2>&1 | head -1
  Solution for dune.lock

Flags can also be given as tags. BUG: the solver selects a version to avoid:

  $ mkpkg foo 1 <<EOF
  > EOF
  $ mkpkg foo 2 <<EOF
  > tags: "flags:avoid-version"
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.2
