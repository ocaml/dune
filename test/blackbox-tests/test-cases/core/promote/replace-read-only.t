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
  $ chmod 444 generated
  $ echo second > input
  $ dune build generated
  $ cat generated
  second
