Replacing a previously-cached external symlink target with a broken symlink
should report "Broken symbolic link", matching a clean build.

  $ mkdir -p external project
  $ echo hello > external/target
  $ ln -s target external/link
  $ external=$PWD/external
  $ cd project
  $ make_dune_project 3.24
  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (deps "$external/link")
  >  (action (with-stdout-to out (run cat "$external/link"))))
  > EOF

  $ dune build --wait-for-filesystem-clock out
  $ cat _build/default/out
  hello

Now break the symlink:

  $ rm "$external/target"
  $ dune build --wait-for-filesystem-clock out 2>&1 | sed 's/characters [0-9]*-[0-9]*/characters X-Y/'
  File "dune", lines 1-4, characters X-Y:
  1 | (rule
  2 |  (target out)
  3 |  (deps "$TESTCASE_ROOT/external/link")
  4 |  (action (with-stdout-to out (run cat "$TESTCASE_ROOT/external/link"))))
  Error: File unavailable:
  $TESTCASE_ROOT/external/link
  Broken symbolic link
  [1]

A fresh build reports the broken symbolic link:

  $ dune build --build-dir _build-fresh out 2>&1 | sed 's/characters [0-9]*-[0-9]*/characters X-Y/'
  File "dune", lines 1-4, characters X-Y:
  1 | (rule
  2 |  (target out)
  3 |  (deps "$TESTCASE_ROOT/external/link")
  4 |  (action (with-stdout-to out (run cat "$TESTCASE_ROOT/external/link"))))
  Error: File unavailable:
  $TESTCASE_ROOT/external/link
  Broken symbolic link
  [1]
