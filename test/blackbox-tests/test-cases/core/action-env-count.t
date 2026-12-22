The environment of the actions of a directory, which includes [PATH], should
be composed once per directory rather than once per action. Here we count how
many times it is composed.

  $ make_dune_project 3.0

  $ count() {
  >   DUNE_TRACE=+debug dune build "$@"
  >   dune trace cat | jq -s 'map(select(.name == "action-env")) | length'
  > }

  $ cat > tool.sh <<EOF
  > #!/bin/sh
  > EOF
  $ chmod +x tool.sh

Five rules:

  $ cat > dune <<EOF
  > (rule (with-stdout-to a (echo a)))
  > (rule (with-stdout-to b (echo b)))
  > (rule (with-stdout-to c (echo c)))
  > (rule (with-stdout-to d (echo d)))
  > (rule (with-stdout-to e (echo e)))
  > EOF
  $ count
  5

The same rules with [(env (binaries ...))]:

  $ cat >> dune <<EOF
  > (env (_ (binaries (tool.sh as tool))))
  > EOF
  $ count
  5

Type checking a library with three modules:

  $ touch x.ml y.ml z.ml
  $ cat > dune <<EOF
  > (library (name foo))
  > EOF
  $ count @check
  32

The same library with [(env (binaries ...))]:

  $ cat >> dune <<EOF
  > (env (_ (binaries (tool.sh as tool))))
  > EOF
  $ count @check
  32
