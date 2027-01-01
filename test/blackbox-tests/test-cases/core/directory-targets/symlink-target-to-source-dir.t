Replacing a directory target that produced a symlink to another build directory
with a source directory causes `Load_rules.remove_old_artifacts` to follow the
symlink, delete unrelated build targets, and leave `Rule_cache` stale.

  $ make_dune_project 3.24

  $ mkdir other
  $ cat > other/dune <<'EOF'
  > (rule
  >  (target keep.txt)
  >  (action (write-file keep.txt "important")))
  > EOF

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir sub))
  >  (deps other/keep.txt)
  >  (action (bash "ln -s other sub")))
  > 
  > (rule
  >  (target out)
  >  (deps other/keep.txt)
  >  (action (copy other/keep.txt out)))
  > EOF

  $ dune build sub

Remove the directory target rule and create a source directory `sub/`:

  $ cat > dune <<'EOF'
  > (rule
  >  (target out)
  >  (deps other/keep.txt)
  >  (action (copy other/keep.txt out)))
  > EOF
  $ mkdir sub
  $ echo hello > sub/new.txt

CR: Building `sub/new.txt` follows `_build/default/sub -> other`, deletes
`_build/default/other/keep.txt`, and writes `sub/new.txt` into `other/`:

  $ dune build sub/new.txt
  $ test -e _build/default/other/keep.txt && echo present || echo deleted
  deleted
  $ test -e _build/default/other/new.txt && echo leaked || echo clean
  leaked

Subsequent builds depending on `other/keep.txt` hit stale `Rule_cache` and fail:

  $ dune build out
  File "dune", lines 1-4, characters 0-79:
  1 | (rule
  2 |  (target out)
  3 |  (deps other/keep.txt)
  4 |  (action (copy other/keep.txt out)))
  Error: stat(_build/default/other/keep.txt): No such file or directory
  [1]
