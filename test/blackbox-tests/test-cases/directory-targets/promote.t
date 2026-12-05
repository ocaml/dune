Promotion of directory targets.

  $ mkdir test; cd test
  $ make_directory_targets_project 3.0
  $ write_promoted_directory_target_rule() {
  > local mode="$1"
  > cat > dune <<EOF
  > (rule
  >  (mode ${mode})
  >  (deps (sandbox always))
  >  (targets a (dir dir))
  >  (action (bash "\| echo a > a;
  >                "\| mkdir -p dir/subdir;
  >                "\| echo b > dir/b;
  >                "\| echo c > dir/c;
  >                "\| echo d > dir/subdir/d
  > )))
  > EOF
  > }
  $ write_promoted_directory_target_rule promote

  $ dune build a
  $ cat a dir/b dir/c dir/subdir/d
  a
  b
  c
  d

If a destination directory is taken up by a file, Dune deletes it.

  $ rm -rf dir
  $ mkdir dir
  $ touch dir/subdir
  $ dune build a
  $ cat a dir/b dir/c dir/subdir/d
  a
  b
  c
  d

If a destination file is taken up by a directory, Dune deletes it.

  $ rm dir/b
  $ mkdir -p dir/b
  $ touch dir/b
  $ dune build a
  $ cat a dir/b dir/c dir/subdir/d
  a
  b
  c
  d

A directory declared as a file target is rejected before promotion:

  $ make_directory_targets_project 3.2

  $ cat > dune <<EOF
  > (rule
  >  (targets blah-blah)
  >  (deps (sandbox always))
  >  (mode promote)
  >  (action (bash "mkdir %{targets}")))
  > EOF

  $ dune build
  File "dune", lines 1-5, characters 0-104:
  1 | (rule
  2 |  (targets blah-blah)
  3 |  (deps (sandbox always))
  4 |  (mode promote)
  5 |  (action (bash "mkdir %{targets}")))
  Error: Error trying to read targets after a rule was run:
  - blah-blah: Directory produced for a file target. Use (dir blah-blah).
  [1]

Promoting into a different directory should preserve the tree below the
promoted directory target.

  $ write_promoted_directory_target_rule "(promote (into another_dir))"
  $ dune build a
  $ cat _build/default/dir/subdir/d
  d

  $ find another_dir -type f | sort
  another_dir/a
  another_dir/dir/b
  another_dir/dir/c
  another_dir/dir/subdir/d

Test cleaning up unexpected files and directories in directory targets.

  $ write_promoted_directory_target_rule "(promote)"

  $ mkdir -p dir/unexpected-dir-1
  $ mkdir -p dir/subdir/unexpected-dir-2
  $ touch dir/unexpected-file-1
  $ touch dir/unexpected-dir-1/unexpected-file-2
  $ touch dir/subdir/unexpected-file-3
  $ dune build a

  $ ls dir | grep unexpected
  [1]
  $ ls dir/subdir | grep unexpected
  [1]

Building files directly inside an already-promoted directory target must still
run the rule rather than copying stale promoted files from the source tree.

  $ cd ..
  $ mkdir inside-build; cd inside-build
  $ make_directory_targets_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (deps src (sandbox always))
  >  (targets (dir dir))
  >  (action
  >   (bash "mkdir -p dir/subdir; cat src > dir/b; cat src > dir/subdir/d")))
  > EOF
  $ echo v1 > src
  $ dune build dir
  $ cat dir/b dir/subdir/d
  v1
  v1

  $ echo v2 > src
  $ touch dir/stale
  $ dune build dir/b
  $ cat _build/default/dir/b dir/b
  v2
  v2
  $ test ! -e dir/stale

  $ echo v3 > src
  $ dune build dir/subdir/d
  $ cat _build/default/dir/subdir/d dir/subdir/d
  v3
  v3

Rules in another directory depending on files inside an already-promoted
directory target must see the regenerated files rather than stale source copies.

  $ cd ..
  $ mkdir cross-dir-dep; cd cross-dir-dep
  $ make_directory_targets_project 3.0
  $ mkdir producer consumer
  $ cat > producer/dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (deps src (sandbox always))
  >  (targets (dir dir))
  >  (action
  >   (bash "mkdir -p dir/subdir; cat src > dir/b; cat src > dir/subdir/d")))
  > EOF
  $ cat > consumer/dune <<'EOF'
  > (rule
  >  (alias check)
  >  (deps ../producer/dir/b ../producer/dir/subdir/d)
  >  (action (run cat %{deps})))
  > EOF
  $ echo v1 > producer/src
  $ dune build @consumer/check
  v1
  v1
  $ echo v2 > producer/src
  $ dune build @consumer/check
  v2
  v2

With (promote (only <glob>)), only matching files inside the directory target
are promoted into the source tree, while non-matching files remain buildable
from the directory target even after the source directory exists.

  $ cd ..
  $ mkdir promote-only; cd promote-only
  $ make_directory_targets_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (mode (promote (only *.txt)))
  >  (deps src (sandbox always))
  >  (targets (dir dir))
  >  (action
  >   (bash "mkdir -p dir/sub; cat src > dir/keep.txt; cat src > dir/skip.bin; cat src > dir/sub/keep.txt")))
  > EOF
  $ echo v1 > src
  $ dune build dir
  $ find dir -type f | sort
  dir/keep.txt
  dir/sub/keep.txt
  $ cat _build/default/dir/skip.bin
  v1

  $ echo v2 > src
  $ dune build dir/skip.bin
  $ cat _build/default/dir/skip.bin dir/keep.txt dir/sub/keep.txt
  v2
  v2
  v2
  $ test ! -e dir/skip.bin

With --ignore-promoted-rules, once the promoted directory target exists in the
source tree, Dune falls back to the promoted source files instead of running
the rule.

  $ cd ..
  $ mkdir ignore-promoted; cd ignore-promoted
  $ make_directory_targets_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (deps (sandbox always))
  >  (targets (dir dir))
  >  (action
  >   (bash "echo running-rule; mkdir -p dir/sub; echo generated > dir/a; echo nested > dir/sub/b")))
  > EOF
  $ dune build dir
  running-rule
  $ echo from-source > dir/a
  $ dune build --ignore-promoted-rules dir/a dir/sub/b
  $ cat _build/default/dir/a _build/default/dir/sub/b
  from-source
  nested
