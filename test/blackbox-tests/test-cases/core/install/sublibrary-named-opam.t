A sub-library named opam is installed in lib/<pkg>/opam, where Dune also
installs the opam file of the package. The opam file is not installed in that
case. See #4068.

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
  $ ls _build/install/default/lib/test
  META
  dune-package
  opam
  $ ls _build/install/default/lib/test/opam
  test.a
  test.cma
  test.cmi
  test.cmt
  test.cmx
  test.cmxa
  test.cmxs
  test.ml
