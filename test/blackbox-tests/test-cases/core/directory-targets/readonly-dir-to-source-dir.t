Replacing a directory target containing a read-only (0555) subdirectory with a
source directory leaves `_build/default/sub/ro` read-only and breaks subsequent
incremental builds with `EACCES`.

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

CR: Cleaning `sub/ro/old.txt` fails with `Permission denied` because
`_build/default/sub/ro` still has mode 0555:

  $ dune build sub/ro/new.txt
  Error: unlink(_build/default/sub/ro/old.txt): Permission denied
  [1]
