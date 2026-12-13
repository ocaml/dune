Variables set with (env-vars ...) are part of the environment of user rules.
Changing their value should re-run the rules that read them.

See #17355.

  $ cat >dune-project <<EOF
  > (lang dune 3.0)
  > EOF

  $ cat >dune <<EOF
  > (rule
  >  (targets out)
  >  (action (with-stdout-to out (system "echo \$FOO"))))
  > EOF

  $ setenv () {
  >   cat >dune-workspace <<EOF
  > (lang dune 3.0)
  > (env (_ (env-vars (FOO $1))))
  > EOF
  > }

  $ setenv one
  $ dune build ./out
  $ cat _build/default/out
  one

Change the value in the workspace:

  $ setenv two
  $ dune build ./out
  $ cat _build/default/out
  two

With the shared cache enabled, a clean build does not restore the output built
with the old value:

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ rm -rf _build
  $ setenv three
  $ dune build ./out
  $ cat _build/default/out
  three
  $ setenv four
  $ rm -rf _build
  $ dune build ./out
  $ cat _build/default/out
  four
  $ unset DUNE_CACHE DUNE_CACHE_ROOT

The same holds for an (env) stanza in a dune file, including one inherited
from a parent directory:

  $ rm -f dune-workspace dune
  $ mkdir sub
  $ cat >dune <<EOF
  > (env (_ (env-vars (BAR one))))
  > EOF
  $ cat >sub/dune <<EOF
  > (rule
  >  (targets out)
  >  (action (with-stdout-to out (system "echo \$BAR"))))
  > EOF
  $ dune build ./sub/out
  $ cat _build/default/sub/out
  one
  $ cat >dune <<EOF
  > (env (_ (env-vars (BAR two))))
  > EOF
  $ dune build ./sub/out
  $ cat _build/default/sub/out
  two
