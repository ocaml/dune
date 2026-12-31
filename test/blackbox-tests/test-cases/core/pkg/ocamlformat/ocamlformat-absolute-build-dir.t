Dev tools with an absolute build directory.

  $ mkdir proj
  $ cd proj
  $ make_fake_ocamlformat "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.2"
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg

The build directory is inside the workspace, given as an absolute path:

  $ dune fmt --preview --build-dir="$PWD/_other_build"
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]
  $ dune tools install ocamlformat --build-dir="$PWD/_other_build"

The build directory is outside the workspace:

  $ dune fmt --preview --build-dir="$PWD/../outside"
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]
  $ dune tools install ocamlformat --build-dir="$PWD/../outside"
