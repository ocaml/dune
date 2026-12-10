`dune fmt` prefers the locked OCamlFormat dev tool over one from the project's
regular package dependencies. Without a dev tool lock it uses the dependency.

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

Without a dev tool lock, `dune fmt` invokes ocamlformat.0.26.2 from the project
dependencies.
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]

Install the newer OCamlFormat as a dev tool. Formatting uses it instead of the
project dependency.
  $ dune tools install ocamlformat
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.3
  $ dune fmt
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

Removing only the dev tool lock causes formatting to use the project dependency
again, even though the built dev tool is still present.
  $ rm -r "${dev_tool_lock_dir}"
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -formatted with version 0.26.3
  +formatted with version 0.26.2
  [1]
