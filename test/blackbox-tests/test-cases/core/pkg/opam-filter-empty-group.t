Lock packages with an empty group in a filter. It is true, so `!()` is false.

  $ mkrepo
  $ make_dune_project 3.25
  $ cat >> dune-project <<EOF
  > (package (name x) (allow_empty) (depends foo))
  > EOF
  $ add_mock_repo_if_needed

Only the second build command is dropped:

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
  
  (build
   (all_platforms ((action (run echo first)))))

A package that is never available cannot be locked:

  $ mkpkg foo 1 <<EOF
  > available: [!()]
  > EOF
  $ dune pkg lock 2>&1 | head -1
  Error:
  [1]
