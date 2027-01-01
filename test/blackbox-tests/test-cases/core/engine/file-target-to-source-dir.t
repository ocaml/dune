Replacing a file target or copied source file in `_build/` with a source
directory and building a target inside that directory directly must remove the
stale non-directory build artifact rather than failing with ENOTDIR.

  $ make_dune_project 3.20

Case 1: file target replaced by an immediate source directory.

  $ cat > dune <<'EOF'
  > (rule
  >  (target sub)
  >  (action (write-file sub old-file)))
  > EOF
  $ dune build sub
  $ cat _build/default/sub
  old-file

  $ rm dune
  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (target gen)
  >  (action (write-file gen ok)))
  > EOF
  $ dune build sub/gen
  $ cat _build/default/sub/gen
  ok

Case 2: file target replaced by a nested source directory.

  $ cat > dune <<'EOF'
  > (rule
  >  (target deep)
  >  (action (write-file deep old-file)))
  > EOF
  $ dune build deep
  $ cat _build/default/deep
  old-file

  $ rm dune
  $ mkdir -p deep/nested
  $ cat > deep/nested/dune <<'EOF'
  > (rule
  >  (target gen)
  >  (action (write-file gen ok)))
  > EOF
  $ dune build deep/nested/gen
  $ cat _build/default/deep/nested/gen
  ok

Case 3: copied source file replaced by a source directory.

  $ echo old-src > src_to_dir
  $ dune build src_to_dir
  $ cat _build/default/src_to_dir
  old-src

  $ rm src_to_dir
  $ mkdir src_to_dir
  $ echo new-src > src_to_dir/a.txt
  $ dune build src_to_dir/a.txt
  $ cat _build/default/src_to_dir/a.txt
  new-src
