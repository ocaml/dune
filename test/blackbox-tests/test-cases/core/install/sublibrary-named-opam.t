A sub-library named opam is installed in lib/<pkg>/opam, where Dune also
installs the opam file of the package. See #4068.

  $ cat > dune-project << EOF
  > (lang dune 3.0)
  > (package (name test))
  > EOF
  $ touch test.opam test.ml
  $ cat > dune << EOF
  > (library
  >  (name test)
  >  (public_name test.opam))
  > EOF

  $ dune build @install
  Error: Unable to read directory _build/install/default/lib/test/opam
  Reason: opendir(_build/install/default/lib/test/opam): Not a directory
  -> required by _build/default/test.install
  -> required by alias install
  [1]
  $ ls _build/install/default/lib/test
  META
  dune-package
  opam
