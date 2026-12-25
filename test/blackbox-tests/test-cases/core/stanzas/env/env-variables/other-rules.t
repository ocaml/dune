Changing a variable set with (env-vars ...) does not rebuild the compilation
rules of a library in the same directory.

See #17355.

  $ cat >dune-project <<EOF
  > (lang dune 3.0)
  > EOF

  $ cat >dune <<EOF
  > (library (name foo))
  > (rule
  >  (targets out)
  >  (action (with-stdout-to out (system "echo \$FOO"))))
  > EOF

  $ cat >foo.ml <<EOF
  > let x = 1
  > EOF

  $ setenv () {
  >   cat >dune-workspace <<EOF
  > (lang dune 3.0)
  > (env (_ (env-vars ($1 "$2"))))
  > EOF
  > }

  $ rebuilt () {
  >   dune build @all
  >   dune trace cat | jq_dune -s '[.[] | processes | .args | targets[]]'
  > }

  $ setenv FOO one
  $ dune build @all

Change the value and list the targets rebuilt by the next build:

  $ setenv FOO two
  $ rebuilt
  [
    "_build/default/out"
  ]

The same for variables that affect compilation. OCAMLPATH:

  $ setenv OCAMLPATH /one
  $ dune build @all
  $ setenv OCAMLPATH /two
  $ rebuilt
  [
    "_build/default/out"
  ]

PATH, with a directory added at the end:

  $ setenv PATH "$PATH:/one"
  $ dune build @all
  $ setenv PATH "$PATH:/two"
  $ rebuilt
  [
    "_build/default/out"
  ]

OCAMLPARAM:

  $ setenv OCAMLPARAM _,g=0
  $ dune build @all
  $ setenv OCAMLPARAM _,g=1
  $ rebuilt
  [
    "_build/default/out"
  ]
