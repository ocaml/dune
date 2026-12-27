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
  $ cat out/sub/a
  hello
