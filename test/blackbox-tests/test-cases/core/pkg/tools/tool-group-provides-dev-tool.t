A tool group replacing a builtin dev tool may provide its executable from a
package with another name. Formatting finds ocamlformat the same way as
`dune tools exec`, through the package listing it in its executables.

  $ mkrepo
  $ make_mock_dev_tool_package my-formatter ocamlformat "formatted by the group"

  $ mkdir .bin
  $ cat > .bin/ocamlformat <<EOF
  > #!/bin/sh
  > echo "formatted by ocamlformat from PATH"
  > EOF
  $ chmod +x .bin/ocamlformat
  $ export PATH=$PWD/.bin:$PATH

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ cat > foo.ml <<EOF
  > let () = print_endline "Hello, world"
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (name ocamlformat)
  >  (tools (my-formatter (executables ocamlformat)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune tools install ocamlformat
  Solution for _build/.dev-tools.locks/ocamlformat:
  - my-formatter.0.0.1

  $ dune tools exec ocamlformat
       Running 'ocamlformat'
  formatted by the group

Formatting uses the group's ocamlformat:

  $ dune build @fmt
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted by the group
  [1]
