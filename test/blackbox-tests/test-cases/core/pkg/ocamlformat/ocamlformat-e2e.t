Exercises end to end, locking and building ocamlformat dev tool.

  $ mkrepo

  $ make_fake_ocamlformat "0.26.2"
  $ make_fake_ocamlformat "0.26.3"

Add the tar file for the fake curl to copy it:
  $ echo ocamlformat-0.26.2.tar > fake-curls
  $ PORT=1

  $ make_ocamlformat_opam_pkg "0.26.2" $PORT

Add the tar file for the fake curl to copy it:
  $ echo ocamlformat-0.26.3.tar >> fake-curls
  $ PORT=2

We consider this version of OCamlFormat as the latest version:
  $ make_ocamlformat_opam_pkg "0.26.3" $PORT

Make dune-project that uses the mocked dev-tool opam-reposiotry.
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg

Without a ".ocamlformat" file, "dune fmt" takes the latest version of
OCamlFormat.
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.3
  [1]

Create .ocamlformat file
  $ cat > .ocamlformat <<EOF
  > version = 0.26.2
  > EOF

With a ".ocamlformat" file, "dune fmt" takes the version mentioned inside ".ocamlformat"
file.
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]

Formating a second time would not trigger the lock/solve.
  $ DUNE_TRACE=+sat dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]

  $ dune trace cat | jq -s '[ .[] | select(.name == "solve") ] | length'
  0
