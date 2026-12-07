Test that checks the interaction of `dune fmt` with `dune tools install
ocamlformat`.

  $ mkrepo

Set up a ocamlformat via OPAM package:

  $ OCAMLFORMAT_VERSION="0.26.2"
  $ make_fake_ocamlformat "${OCAMLFORMAT_VERSION}"
  $ echo "ocamlformat-${OCAMLFORMAT_VERSION}.tar" > fake-curls
  $ PORT=1
  $ make_ocamlformat_opam_pkg "${OCAMLFORMAT_VERSION}" $PORT

Make another ocamlformat, from path:

  $ mkdir .fakebin
  $ cat > .fakebin/ocamlformat <<EOF
  > #!/bin/sh
  > echo "ocamlformat from PATH, not pkg" >&2
  > exit 1
  > EOF
  $ chmod +x .fakebin/ocamlformat

Add our fake ocamlformat to shadow whatever might be installed on the test
system with a binary with known behaviour:

  $ export PATH=$(pwd)/.fakebin:$PATH

Set up the project to be able to use ocamlformat:

  $ make_project_with_dev_tool_lockdir
  $ cat > .ocamlformat <<EOF
  > version = ${OCAMLFORMAT_VERSION}
  > EOF

Without a lock directory, `dune fmt` uses ocamlformat from PATH instead of
locking the tool, even if the old opt-in variable is set:

  $ DUNE_CONFIG__LOCK_DEV_TOOL=enabled dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  ocamlformat from PATH, not pkg
  [1]
  $ test ! -e "${dev_tool_lock_dir}"

Installing ocamlformat via `dune tools install` should work:

  $ dune tools install ocamlformat
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2

Formatting now uses the locked ocamlformat instead of the one from PATH:

  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let () = print_endline "Hello, world"
  +formatted with version 0.26.2
  [1]

It should use the ocamlformat from PATH when the lock dir is deleted:

  $ rm -r "${dev_tool_lock_dir}"
  $ dune fmt --preview
  File "foo.ml", line 1, characters 0-0:
  ocamlformat from PATH, not pkg
  [1]
