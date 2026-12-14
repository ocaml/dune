Changing the input must replace a read-only promoted target, even on Windows.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (action (copy input generated)))
  > EOF
  $ echo first > input
  $ dune build generated
  $ cat generated
  first

Use native permissions so the file has the read-only attribute on Windows.

  $ echo 'Unix.chmod "generated" 0o444' > readonly.ml
  $ ocaml -I +unix unix.cma readonly.ml
  $ echo second > input
  $ dune build generated
  $ cat generated
  second
