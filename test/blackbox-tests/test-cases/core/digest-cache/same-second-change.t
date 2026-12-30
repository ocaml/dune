Change a directory while Dune is running, after Dune has read it but within the
same second. Its size and permissions do not change either. The timestamps are
set explicitly, so that the test does not depend on how fast it runs.

  $ make_dune_project 3.20
  $ mkdir dir
  $ touch dir/a
  $ touch -d "2020-01-01 00:00:00.25" dir
  $ cat > dune <<'EOF'
  > (rule
  >  (alias list)
  >  (action (echo "%{deps}\n"))
  >  (deps (glob_files dir/*)))
  > (rule
  >  (alias change)
  >  (deps (glob_files dir/*))
  >  (action
  >   (progn
  >    (run touch ../../dir/b)
  >    (run touch -d "2020-01-01 00:00:00.75" ../../dir))))
  > EOF

  $ dune build @change

BUG: On Windows, the next build does not notice the new file.

  $ dune build @list
  dir/a
