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
  > (env (_ (env-vars (FOO $1))))
  > EOF
  > }

  $ setenv one
  $ dune build @all

Change the value and list the targets rebuilt by the next build:

  $ setenv two
  $ dune build @all
  $ dune trace cat | jq_dune -s '[.[] | processes | .args | targets[]]'
  [
    "_build/default/out"
  ]
