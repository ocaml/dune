Promoting a directory target with more files than Dune may open.

  $ make_dune_project 3.26

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (mode promote)
  >  (action
  >   (system "mkdir out; for i in $(seq 300); do echo $i > out/$i; done")))
  > EOF

BUG: all files are promoted at the same time. See #19467.

  $ (ulimit -n 256; dune build out 2>log)
  [1]
  $ grep -o "Too many open files" log | sort -u
  Too many open files
