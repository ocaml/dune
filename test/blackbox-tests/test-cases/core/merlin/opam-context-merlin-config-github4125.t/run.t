  $ ocamlc_where="$(ocamlc -where)"
  $ export BUILD_PATH_PREFIX_MAP="/OCAMLC_WHERE=$ocamlc_where:$BUILD_PATH_PREFIX_MAP"

Dune only asks opam for its version and the switch environment. A stub
answering those two queries stands in for a real switch, so the test does not
depend on the opam installation of the environment running it.

  $ mkdir bin prefix
  $ cat >bin/opam <<EOF
  > #!/bin/sh
  > case "\$*" in
  >   "--version --color=never") echo 2.1.0 ;;
  >   "config env --switch cross --sexp --set-switch")
  >     echo '(("OPAM_SWITCH_PREFIX" "$PWD/prefix"))' ;;
  >   *) echo "unexpected opam invocation: \$*" >&2; exit 1 ;;
  > esac
  > EOF
  $ chmod +x bin/opam
  $ export PATH="$PWD/bin:$PATH"

  $ cat >dune-workspace <<EOF
  > (lang dune 2.0)
  > (context (default))
  > (context
  > (opam
  >  (name cross)
  >  (switch cross)
  >  (merlin)))
  > EOF

  $ dune build

  $ ls -a _build/cross/.merlin-conf
  .
  ..
  lib-foo

  $ dune ocaml merlin dump-config --format=json "$PWD" | jq_dune -r '
  >   merlinEntry("Foo")
  >   | merlinJsonEntryWithConfigNames(["STDLIB", "UNIT_NAME"])
  > '
  Foo: _build/cross/foo
  ["STDLIB","/OCAMLC_WHERE"]
  ["UNIT_NAME","foo"]
  Foo: _build/cross/foo.ml
  ["STDLIB","/OCAMLC_WHERE"]
  ["UNIT_NAME","foo"]
