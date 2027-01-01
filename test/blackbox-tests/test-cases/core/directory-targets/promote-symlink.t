Promoting a directory target should replace symlinks in the source tree with
real directories instead of following them into unrelated directories.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (data_only_dirs other)
  > (rule
  >  (targets (dir d))
  >  (mode promote)
  >  (action (system "mkdir -p d/sub && echo gen > d/sub/a.txt")))
  > EOF

Top-level symlink pointing to an unrelated directory:

  $ mkdir -p other && echo keep > other/keep.txt
  $ ln -s other d

CR: Promotion follows the symlink `d -> other`, deletes `other/keep.txt`, and
writes `sub/a.txt` into `other`.

  $ dune build d
  $ test -L d && echo symlink || echo dir
  symlink
  $ ls other
  sub

Symlinked subdirectory pointing to an unrelated directory:

  $ rm -rf d other
  $ mkdir -p other d && echo keep > other/keep.txt
  $ ln -s ../other d/sub

CR: Promotion writes `a.txt` into `other`, deletes `d/sub`, and then fails
during stale-file cleanup.

  $ dune build d
  File "dune", lines 2-5, characters 0-103:
  2 | (rule
  3 |  (targets (dir d))
  4 |  (mode promote)
  5 |  (action (system "mkdir -p d/sub && echo gen > d/sub/a.txt")))
  Error: Cannot promote files to "d/sub".
  Reason: stat(d/sub): No such file or directory
  -> required by _build/default/d
  [1]
  $ ls other
  a.txt
  keep.txt
