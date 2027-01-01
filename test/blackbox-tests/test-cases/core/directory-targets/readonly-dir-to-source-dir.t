Replacing a directory target containing a read-only (0555) subdirectory with a
source directory restores write permissions on `_build/default/sub/ro` so stale
artifacts are cleaned and incremental builds succeed.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir sub))
  >  (action
  >   (bash
  >    "\| mkdir -p sub/ro
  >    "\| echo old > sub/ro/old.txt
  >    "\| chmod 0555 sub/ro
  >   )))
  > EOF

  $ dune build sub

Remove the directory target rule and create a source directory `sub/ro/`:

  $ rm dune
  $ mkdir -p sub/ro
  $ echo new > sub/ro/new.txt

Cleaning `sub/ro/old.txt` restores write permissions and copies `sub/ro/new.txt`:

  $ dune build sub/ro/new.txt
  $ cat _build/default/sub/ro/new.txt
  new
  $ test ! -e _build/default/sub/ro/old.txt && echo cleaned
  cleaned

Replacing a nested subdirectory inside a read-only (0555) directory with a
source file also restores write permissions and removes the stale directory:

  $ rm -rf sub
  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir sub))
  >  (action
  >   (bash
  >    "\| mkdir -p sub/ro/nested
  >    "\| echo inner > sub/ro/nested/file.txt
  >    "\| chmod 0555 sub/ro
  >   )))
  > EOF

  $ dune build sub
  $ rm dune
  $ mkdir -p sub/ro
  $ echo replacement > sub/ro/nested

  $ dune build sub/ro/nested
  $ cat _build/default/sub/ro/nested
  replacement
