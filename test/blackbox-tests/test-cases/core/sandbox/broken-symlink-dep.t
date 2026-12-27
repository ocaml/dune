Depending on a broken symlink target in a sandboxed rule should report a
clear broken-symlink user error instead of a raw stat ENOENT error.

  $ mkdir -p ext project
  $ echo hi > ext/target
  $ ext=$PWD/ext
  $ cd project
  $ make_dune_project 3.24
  $ cat > dune <<EOF
  > (rule
  >  (target link)
  >  (action (bash "ln -s '$ext/target' link")))
  > (rule
  >  (target out)
  >  (deps link (sandbox always))
  >  (action (bash "touch out")))
  > EOF

  $ dune build link
  $ rm "$ext/target"
  $ dune build out
  File "dune", lines 4-7, characters 0-79:
  4 | (rule
  5 |  (target out)
  6 |  (deps link (sandbox always))
  7 |  (action (bash "touch out")))
  Error: stat(_build/default/link): No such file or directory
  [1]
