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
  File "src/dune_lang/stanzas/mode_conf.ml", line 61, characters 8-14:
  File "src/dune_lang/stanzas/mode_conf.ml", line 61, characters 8-14:
  Assertion failed
  Raised at Dune_lang__Mode_conf.set_of_list.(fun) in file
    "src/dune_lang/stanzas/mode_conf.ml", line 61, characters 8-20
  Called from Dune_lang__Mode_conf.Map.update in file
  [1]

  $ test_modes 'byte :standard'
  File "dune", line 3, characters 8-12:
  3 |  (modes byte :standard))
              ^^^^
  Error: already configured
  [1]

So is `best`:

  $ test_modes ':standard best'
  File "dune", lines 1-3, characters 0-45:
  1 | (library
  2 |  (name foo)
  3 |  (modes :standard best))
  Error: already configured
  [1]

A mode that is listed twice is still an error:

  $ test_modes 'native native'
  File "dune", line 3, characters 8-14:
  3 |  (modes native native))
              ^^^^^^
  Error: already configured
  [1]
