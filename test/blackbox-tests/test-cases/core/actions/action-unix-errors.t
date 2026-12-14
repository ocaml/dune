Unix and system errors raised while executing built-in actions should report
the rule location.

1. Redirected stdout failing on a read-only target copied from the sandbox
(#11506):

  $ mkdir redirect-error
  $ cd redirect-error
  $ make_dune_project 3.24
  $ mkdir sub
  $ echo '{}' > sub/file.json
  $ cat > dune <<EOF
  > (rule
  >  (target f.json)
  >  (action
  >   (with-stdout-to %{target}
  >    (copy sub/file.json f.json))))
  > EOF

  $ dune build f.json 2>&1 | censor
  File "dune", lines 1-5, characters 0-93:
  1 | (rule
  2 |  (target f.json)
  3 |  (action
  4 |   (with-stdout-to %{target}
  5 |    (copy sub/file.json f.json))))
  Error:
  open(_build/.sandbox/$DIGEST/default/f.json): Permission denied
  [1]
  $ cd ..

2. A copy action failing when the destination is an existing directory:

  $ mkdir copy-error
  $ cd copy-error
  $ make_dune_project 3.24
  $ mkdir sub
  $ echo '{}' > sub/file.json
  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (action
  >   (progn
  >    (bash "mkdir out")
  >    (copy sub/file.json out))))
  > EOF

  $ dune build out 2>&1 | censor
  File "dune", lines 1-6, characters 0-90:
  1 | (rule
  2 |  (target out)
  3 |  (action
  4 |   (progn
  5 |    (bash "mkdir out")
  6 |    (copy sub/file.json out))))
  Error: _build/.sandbox/$DIGEST/default/out: Is a
  directory
  [1]
  $ cd ..

3. A write-file action failing when the destination is an existing directory:

  $ mkdir write-file-error
  $ cd write-file-error
  $ make_dune_project 3.24
  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (action
  >   (progn
  >    (bash "mkdir out")
  >    (write-file out "hello"))))
  > EOF

  $ dune build out 2>&1 | censor
  File "dune", lines 1-6, characters 0-90:
  1 | (rule
  2 |  (target out)
  3 |  (action
  4 |   (progn
  5 |    (bash "mkdir out")
  6 |    (write-file out "hello"))))
  Error:
  open(_build/.sandbox/$DIGEST/default/out): Is a directory
  [1]
  $ cd ..
