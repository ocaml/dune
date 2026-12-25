When package management is enabled, "dune fmt" invokes the "ocamlformat"
executable from the dev-tool and not the one from the project's regular package
dependencies.

  $ mkrepo

  $ make_fake_ocamlformat "0.26.2"
  $ make_fake_ocamlformat "0.26.3"

  $ make_ocamlformat_opam_pkg "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.3"

Make a project that depends on the fake ocamlformat.0.26.2:
  $ make_project_with_dev_tool_lockdir

Update dune-project to add the dependency on OCamlFormat.
  $ cat > dune-project <<EOF
  > (lang dune 3.13)
  > (package
  >  (name foo)
  >  (depends (ocamlformat (= 0.26.2))))
  > EOF

Lock and build the project to make OCamlFormat from the project dependencies available.
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - ocamlformat.0.26.2

"dune fmt" does not invoke the OCamlFormat binary from the project dependencies
(0.26.2) but instead builds and runs the OCamlFormat binary as a dev-tool
(0.26.3).
  $ dune fmt
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.3
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.3
  Promoting _build/default/foo.ml.corrected to foo.ml.
  [1]
  $ cat foo.ml
  formatted with version 0.26.3
