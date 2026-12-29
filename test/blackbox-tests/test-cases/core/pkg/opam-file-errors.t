Tests for error messages while reading package metadata from opam files

  $ mkrepo
  $ add_mock_repo_if_needed

  $ make_dune_project 3.12

Empty files are not allowed as they lack the format version.
  $ touch x.opam
  $ dune pkg lock
  File "x.opam", line 1, characters 0-0:
  Error: unexpected version
  unsupported or missing file format version; should be 2.0 or older
  [1]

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

Dotted prerelease versions > 2.0 (such as 2.1~rc.1) must still be the first
non-comment line:
  $ cat > x.opam <<EOF
  > name: "x"
  > opam-version: "2.1~rc.1"
  > synopsis: "bar"
  > EOF
  $ dune pkg lock
  File "x.opam", line 1, characters 0-0:
  Warning: Unable to read opam file. Some information about this package such
  as its version will be ignored.
  Reason: File "x.opam", line 2, characters 0-24:
  Error: opam-version must be the first non-comment line
  
  File "x.opam", line 2, characters 0-24:
  2 | opam-version: "2.1~rc.1"
      ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: unable to parse opam file
  opam-version must be the first non-comment line
  [1]

Error spans for late opam-version fields should point at the opam-version line
only rather than bleeding into the following field:
  $ cat > x.opam <<EOF
  > name: "foo"
  > opam-version: "2.1"
  > synopsis: "bar"
  > EOF
  $ dune pkg lock
  File "x.opam", line 1, characters 0-0:
  Warning: Unable to read opam file. Some information about this package such
  as its version will be ignored.
  Reason: File "x.opam", line 2, characters 0-19:
  Error: opam-version must be the first non-comment line
  
  File "x.opam", line 2, characters 0-19:
  2 | opam-version: "2.1"
      ^^^^^^^^^^^^^^^^^^^
  Error: unable to parse opam file
  opam-version must be the first non-comment line
  [1]
