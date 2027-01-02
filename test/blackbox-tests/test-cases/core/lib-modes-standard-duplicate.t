A mode given in the ordered set language of a library's `modes` field can also
come from `:standard`.

  $ make_dune_project 3.8

  $ cat > foo.ml <<EOF
  > let x = 1
  > EOF

  $ test_modes () {
  >   cat > dune <<EOF
  > (library
  >  (name foo)
  >  (modes $1))
  > EOF
  >   dune build @all 2>&1 | head -n 6 && ls _build/default/*.cm*a
  > }

`byte` is in `:standard`:

  $ test_modes ':standard byte'
  _build/default/foo.cma
  _build/default/foo.cmxa

  $ test_modes 'byte :standard'
  _build/default/foo.cma
  _build/default/foo.cmxa

So is `best`:

  $ test_modes ':standard best'
  _build/default/foo.cma
  _build/default/foo.cmxa

A mode that is listed twice is still an error:

  $ test_modes 'native native'
  File "dune", line 3, characters 8-14:
  3 |  (modes native native))
              ^^^^^^
  Error: already configured
  [1]
