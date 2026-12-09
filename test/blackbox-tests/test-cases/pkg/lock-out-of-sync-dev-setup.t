Changing the version constraint of a :with-dev-setup dependency must report the
lock directory as out of sync, for every command that uses it.

  $ mkrepo
  $ mkocamlformat() {
  > mkpkg ocamlformat $1 <<EOF
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/ocamlformat" ]
  >   [ "sh" "-c" "echo 'echo ocamlformat $1' >> %{bin}%/ocamlformat" ]
  >   [ "sh" "-c" "chmod +x %{bin}%/ocamlformat" ]
  > ]
  > EOF
  > }
  $ mkocamlformat 0.28.0
  $ mkocamlformat 0.29.0

  $ write_project() {
  > cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name test)
  >  (allow_empty)
  >  (depends
  >   (ocamlformat
  >    (and
  >     :with-dev-setup
  >     (= $1)))))
  > EOF
  > }

  $ write_project 0.28.0
  $ add_mock_repo_if_needed
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - ocamlformat.0.28.0

  $ dune build
  $ dune exec ocamlformat
  ocamlformat 0.28.0

Change the version of the dev-setup dependency:

  $ write_project 0.29.0

The lock directory is reported as out of sync when building:

  $ dune build
  File "dune.lock/lock.dune", line 1, characters 0-0:
  Error: The lock dir is not in sync with your dune-project
  Hint: run dune pkg lock
  [1]

It is also reported when running the tool:

  $ dune exec ocamlformat
  File "dune.lock/lock.dune", line 1, characters 0-0:
  Error: The lock dir is not in sync with your dune-project
  Hint: run dune pkg lock
  [1]

Even when the tool has not been built yet:

  $ rm -rf _build
  $ dune exec ocamlformat
  File "dune.lock/lock.dune", line 1, characters 0-0:
  Error: The lock dir is not in sync with your dune-project
  Hint: run dune pkg lock
  [1]
