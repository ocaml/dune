`dune install --relocatable` with an absolute `--prefix` used to put the prefix
into site locations twice, as /prefix//prefix/share/... The locations should be
relative to the install prefix, so they still work after the install directory
moves.

See https://github.com/ocaml/dune/issues/5749

  $ cat > dune-project <<EOF
  > (lang dune 3.0)
  > (using dune_site 0.1)
  > (package
  >  (name testsite)
  >  (sites (share libs)))
  > EOF

  $ cat > dune <<EOF
  > (executable
  >  (public_name testsite)
  >  (libraries dune-site))
  > (generate_sites_module
  >  (module sites)
  >  (sites testsite))
  > EOF

  $ cat > testsite.ml <<EOF
  > let () = List.iter (Printf.printf "Libs site: %s\n") Sites.Sites.libs
  > EOF

  $ dune build @install
  $ dune install --relocatable --prefix "$PWD/abs"
  $ ./abs/bin/testsite
  Libs site: $TESTCASE_ROOT/abs/share/testsite/libs

  $ mv abs moved
  $ ./moved/bin/testsite
  Libs site: $TESTCASE_ROOT/moved/share/testsite/libs
