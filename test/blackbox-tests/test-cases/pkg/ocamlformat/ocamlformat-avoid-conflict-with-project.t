`dune fmt` prefers the locked OCamlFormat over the one from PATH, but ordinary
build rules still resolve `ocamlformat` from PATH.

  $ mkrepo

  $ make_fake_ocamlformat "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.2"

Make dune-project that uses the mocked dev-tool opam-reposiotry.
  $ make_project_with_dev_tool_lockdir

Change the 'dune' file to use an executable called 'ocamlformat'
  $ cat > dune <<EOF
  > (executable
  >  (public_name foo))
  > (rule
  >  (target none)
  >  (action
  >     (progn
  >       (run ocamlformat foo.ml)
  >       (run touch none))))
  > EOF

Add a fake executable in the PATH
  $ make_fake_ocamlformat_from_path
  $ which ocamlformat
  $TESTCASE_ROOT/.bin/ocamlformat

Install the dev tool and use it to format the project.
  $ dune tools install ocamlformat
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  $ dune fmt --preview
  File "dune", line 1, characters 0-0:
  --- dune
  +++ dune.corrected
  @@ -1,8 +1,9 @@
   (executable
    (public_name foo))
  +
   (rule
    (target none)
    (action
  -    (progn
  -      (run ocamlformat foo.ml)
  -      (run touch none))))
  +  (progn
  +   (run ocamlformat foo.ml)
  +   (run touch none))))
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]

The rule in the dune file still runs the formatter from PATH.
  $ dune build
  fake ocamlformat from PATH
