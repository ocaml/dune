Excluding a module that does not exist from the (modules ...) field of a
rocq.theory is an error, like for OCaml modules. See #7053.

  $ make_rocq_project 3.26 0.14

  $ echo 'Definition a := 1.' > a.v

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules a \ I.dont.exist))
  > EOF
  $ dune build @check
  File "dune", line 3, characters 14-26:
  3 |  (modules a \ I.dont.exist))
                    ^^^^^^^^^^^^
  Error: Module I.dont.exist is excluded but it doesn't exist.
  [1]

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules :standard \ b))
  > EOF
  $ dune build @check
  File "dune", line 3, characters 22-23:
  3 |  (modules :standard \ b))
                            ^
  Error: Module b is excluded but it doesn't exist.
  [1]

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules \ I.dont.exist))
  > EOF
  $ dune build @check
  File "dune", line 3, characters 12-24:
  3 |  (modules \ I.dont.exist))
                  ^^^^^^^^^^^^
  Error: Module I.dont.exist is excluded but it doesn't exist.
  [1]

Excluding a module that exists is fine:

  $ echo 'Definition b := 1.' > b.v
  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules :standard \ b))
  > EOF
  $ dune build @check

Before (lang dune 3.26) this is still accepted:

  $ make_rocq_project 3.25 0.14
  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules a \ I.dont.exist))
  > EOF
  $ dune build @check
