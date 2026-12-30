Reproduce #8281

When a secondary .opam file has an invalid package name, dune rejects it cleanly
instead of crashing when building @doc.

  $ make_dune_project 2.4
  $ touch x.opam x.y.opam

  $ mkdir x && cd x
  $ cat >dune <<EOF
  > (library
  >  (public_name x))
  > EOF

  $ mkdir y && cd y
  $ cat >dune <<EOF
  > (library
  >  (public_name x.y)
  >  (name x_y))
  > EOF
  $ cd ..

  $ cd ..

  $ dune build @doc
  File "x.y.opam", line 1, characters 0-0:
  Error: "x.y" is an invalid package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: x_y would be a correct package name
  [1]
