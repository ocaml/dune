Dev tools with an absolute build directory.

  $ mkdir proj
  $ cd proj
  $ make_fake_ocamlformat "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.2"
  $ dev_tool_lock_dir="_other_build/.dev-tools.locks/ocamlformat"
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg

The build directory is inside the workspace, given as an absolute path:

  $ dune fmt --preview --build-dir="$PWD/_other_build"
  Solution for
  $TESTCASE_ROOT/proj/_other_build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]
  $ dune tools install ocamlformat --build-dir="$PWD/_other_build"
  Solution for
  $TESTCASE_ROOT/proj/_other_build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2

The build directory is outside the workspace. The workspace configures the
ocamlformat lock directory with its absolute path:

  $ outside="$(dirname "$PWD")/outside"
  $ dev_tool_lock_dir="$outside/.dev-tools.locks/ocamlformat"
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg
  $ dune fmt --preview --build-dir="$outside"
  Solution for
  $TESTCASE_ROOT/outside/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]
  $ dune tools install ocamlformat --build-dir="$outside"
  Solution for
  $TESTCASE_ROOT/outside/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
