Targeted `dune clean <path>` (including `dune clean sub` and `dune clean .`)
does not clean or invalidate `_build/.actions/<ctx>/...`, so anonymous actions
and tests hit stale cache entries instead of re-running.

  $ make_dune_project 3.24

  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (alias runtest)
  >  (action (echo "TEST RAN\n")))
  > EOF

  $ dune build @sub/runtest
  TEST RAN

CR: Cleaning `sub` should force `@sub/runtest` to re-run, but it stays cached:

  $ dune clean sub
  $ dune build @sub/runtest

CR: Cleaning `.` should also force `@sub/runtest` to re-run, but it stays cached:

  $ dune clean .
  $ dune build @sub/runtest
