A directory renamed into place while dune watches is seen by the next build.

  $ echo '(lang dune 3.0)' > dune-project
  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (deps (source_tree d))
  >  (action (with-stdout-to out (system "ls d 2>/dev/null || echo no d"))))
  > EOF

The directory is prepared before dune starts, so that the rename is the only
change dune sees:

  $ mkdir .tmp
  $ touch .tmp/x

  $ start_dune
  $ build out
  Success
  $ cat _build/default/out
  no d

  $ mv .tmp d
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ cat _build/default/out
  x

  $ stop_dune > /dev/null
