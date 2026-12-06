A dev tool whose patch does not apply fails to build. The error does not
point at the patch in the dev tool's lock file.

  $ mkrepo

  $ make_fake_ocamlformat "0.1"

A patch whose context does not match the source:
  $ cat > patch-for-ocamlformat.patch <<EOF
  > diff a/ocamlformat.ml b/ocamlformat.ml
  > --- a/ocamlformat.ml
  > +++ b/ocamlformat.ml
  > @@ -1,1 +1,1 @@
  > -let version = "0.2"
  > +let version = "0.26.2"
  > EOF

  $ mkpkg ocamlformat "0.26.2"  <<EOF
  > build: [ "dune" "build" "-p" name "-j" jobs ]
  > extra-files: ["patch-for-ocamlformat.patch" "md5=$(md5sum patch-for-ocamlformat.patch | cut -f1 -d' ')"]
  > patches: ["patch-for-ocamlformat.patch"]
  > url {
  >  src:"file://$PWD/ocamlformat-0.1.tar"
  >  checksum: [
  >   "md5=$(md5sum ocamlformat-0.1.tar | cut -f1 -d' ')"
  >  ]
  > }
  > EOF
  $ mkdir -p mock-opam-repository/packages/ocamlformat/ocamlformat.0.26.2/files/
  $ cp patch-for-ocamlformat.patch mock-opam-repository/packages/ocamlformat/ocamlformat.0.26.2/files/

  $ make_project_with_dev_tool_lockdir

  $ DUNE_CONFIG__LOCK_DEV_TOOL=enabled dune fmt
  Solution for _build/.dev-tools.locks/ocamlformat:
  - ocamlformat.0.26.2
  Error: Patch could not be applied to "ocamlformat.ml": hunk does not match
  file contents
  -> required by
     _build/_private/default/.dev-tool/ocamlformat/ocamlformat/target/bin/ocamlformat
  -> required by alias fmt
  [1]
