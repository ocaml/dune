Make sure the format rules depends on ".ocamlformat-ignore" file when it exists.

  $ mkrepo

  $ make_fake_ocamlformat "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.2"

Make a project that uses the fake ocamlformat:
  $ make_project_with_dev_tool_lockdir

Add a fake binary in the PATH
  $ make_fake_ocamlformat_from_path
  $ which ocamlformat
  $TESTCASE_ROOT/.bin/ocamlformat

Format without a ".ocamlformat-ignore" file or a dev tool lock directory.
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +fake ocamlformat from PATH
  [1]

Create ".ocamlformat-ignore"
  $ touch .ocamlformat-ignore

Install the dev tool and format with the ".ocamlformat-ignore" file present.
  $ dune tools install ocamlformat
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1,2 @@
  -let () = print_endline "Hello, world"
  +ignoring some files
  +formatted with version 0.26.2
  [1]
  $ ls _build/default/.ocamlformat-ignore
  _build/default/.ocamlformat-ignore

Remove the dev tool lock directory to check that formatting with the tool
from PATH also picks up ".ocamlformat-ignore".
  $ rm -r "${dev_tool_lock_dir}"
  $ dune fmt
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1,2 @@
  -let () = print_endline "Hello, world"
  +ignoring some files
  +fake ocamlformat from PATH
  Promoting _build/default/foo.ml.corrected to foo.ml.
  [1]
  $ ls _build/default/.ocamlformat-ignore
  _build/default/.ocamlformat-ignore
  $ cat foo.ml
  ignoring some files
  fake ocamlformat from PATH
