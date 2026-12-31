Declaring a tool group that provides ocamlformat does not break formatting. As
package management is not enabled and the group is not locked, it uses the
ocamlformat in PATH.

  $ mkrepo
  $ make_mock_dev_tool_package ocamlformat ocamlformat "formatted by the group"

  $ mkdir .bin
  $ cat > .bin/ocamlformat <<EOF
  > #!/bin/sh
  > echo "formatted by ocamlformat from PATH"
  > EOF
  $ chmod +x .bin/ocamlformat
  $ export PATH=$PWD/.bin:$PATH

  $ make_dune_project 3.26
  $ cat > foo.ml <<EOF
  > let x = 1
  > EOF
  $ write_workspace() {
  >   cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  $1
  >  (lock_dir (repositories mock)))
  > EOF
  > }

A group named after the builtin tool, that does not list its executables:

  $ write_workspace "(tools ocamlformat)"
  $ dune build @fmt
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let x = 1
  +formatted by ocamlformat from PATH
  [1]

A group with another name, that lists the executable of the builtin tool:

  $ write_workspace "(name dev) (tools (ocamlformat (executables ocamlformat)))"
  $ dune build @fmt
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let x = 1
  +formatted by ocamlformat from PATH
  [1]
