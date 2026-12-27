Promoting a directory target when a broken symlink exists at a destination
subdirectory path should replace the broken symlink with the directory instead
of failing.

  $ make_dune_project 3.24
  $ mkdir out
  $ ln -s nonexistent out/sub
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (mode promote)
  >  (action (bash "mkdir -p out/sub && echo hello > out/sub/a")))
  > EOF

  $ dune build out
  File "dune", lines 1-4, characters 0-105:
  1 | (rule
  2 |  (targets (dir out))
  3 |  (mode promote)
  4 |  (action (bash "mkdir -p out/sub && echo hello > out/sub/a")))
  Error: out/sub/.#a.dune-temp: No such file or directory
  [1]
  $ cat out/sub/a
  cat: out/sub/a: No such file or directory
  [1]
