Change a directory twice within the same second. Its size and permissions do not
change either.

  $ make_dune_project 3.20
  $ mkdir dir
  $ cat > dune <<'EOF'
  > (rule
  >  (alias list)
  >  (action (echo "%{deps}\n"))
  >  (deps (glob_files dir/*)))
  > EOF

  $ touch dir/a
  $ touch -d "2020-01-01 00:00:00.25" dir
  $ dune build @list
  dir/a

BUG: On Windows, the new file is not noticed.

  $ touch dir/b
  $ touch -d "2020-01-01 00:00:00.75" dir
  $ dune build @list
