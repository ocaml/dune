Targeted `dune clean <path>` (including `dune clean sub` and `dune clean .`)
forces alias rules and tests under the cleaned path to re-run on the next build.

  $ make_dune_project 3.24

  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (alias runtest)
  >  (action (echo "TEST RAN\n")))
  > EOF

  $ dune build @sub/runtest
  TEST RAN

Cleaning `sub` forces `@sub/runtest` to re-run:

  $ dune clean sub
  $ dune build @sub/runtest
  TEST RAN

Cleaning `.` also forces `@sub/runtest` to re-run:

  $ dune clean .
  $ dune build @sub/runtest
  TEST RAN
