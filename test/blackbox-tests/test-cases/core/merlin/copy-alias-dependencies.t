The library has modules foo.ml and bar.ml. The unrelated targets foo and
bar both need the compiled library to determine what to copy. Building the
Merlin configuration must not depend on either chain.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > foo.ml
  $ echo 'let value = 43' > bar.ml
  $ echo data > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (deps foo.cma) (action (with-stdout-to path (echo input.txt))))
  > (rule (action (copy# %{read:path} foo)))
  > (rule (action (copy# %{read:path} intermediate.txt)))
  > (rule (action (copy# intermediate.txt bar)))
  > EOF
  $ dune build @check
  $ test ! -e _build/default/path

Both targets can be built explicitly.

  $ dune build foo bar
  $ test -e _build/default/path
