Tests for error messages while reading package metadata from opam files

  $ mkrepo
  $ add_mock_repo_if_needed

  $ make_dune_project 3.12

Empty opam files are accepted and default to opam-version 2.0.
  $ touch x.opam
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)

Handle the case where opam's parser rejects the file.
  $ cat > x.opam <<EOF
  > opam-version: "2.0"
  > depends: [
  >   "a" { < ("0.1" & "0.2") }
  > ]
  > EOF
  $ dune pkg lock
  File "x.opam", line 1, characters 0-0:
  Warning: Unable to read opam file. Some information about this package such
  as its version will be ignored.
  Reason: File "x.opam", line 3, characters 10-11:
  Error: Parse error
  
  File "x.opam", line 3, characters 10-11:
  3 |   "a" { < ("0.1" & "0.2") }
                ^
  Error: unable to parse opam file
  Parse error
  [1]

Newer opam-version headers are accepted anywhere in the file:
  $ cat > x.opam <<EOF
  > name: "foo"
  > opam-version: "2.1"
  > synopsis: "bar"
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)
