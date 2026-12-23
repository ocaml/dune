Excluding a module that does not exist from the (modules ...) field of a
rocq.theory. See #7053.

  $ make_rocq_project 3.26 0.14

  $ echo 'Definition a := 1.' > a.v

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules a \ I.dont.exist))
  > EOF
  $ dune build @check

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules :standard \ b))
  > EOF
  $ dune build @check

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules \ I.dont.exist))
  > EOF
  $ dune build @check

Excluding a module that exists is fine:

  $ echo 'Definition b := 1.' > b.v
  $ cat > dune <<EOF
  > (rocq.theory
  >  (name foo)
  >  (modules :standard \ b))
  > EOF
  $ dune build @check
