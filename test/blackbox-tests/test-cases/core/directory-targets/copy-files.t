Copy files from inside a directory target

  $ make_directory_targets_project 3.0

Copy from a generated sub-directory
-----------------------------------

This test just documents that copying from a generated sub-directory
causes a cycle. In theory, it would be possible to avoid but it would
requires deep changes in Dune. The cycle exists at the moment because
Dune loads all the rules of a directory at once.

  $ cat >dune <<EOF
  > (rule
  >  (target (dir foo))
  >  (deps (sandbox always))
  >  (action (system "mkdir foo && touch foo/x foo/y foo/z")))
  > (copy_files foo/*)
  > EOF

  $ dune build
  Error: Dependency cycle between:
     Computing directory contents of _build/default
  -> { dir = In_build_dir "default/foo"
     ; predicate = Element (Glob "*")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default
  [1]

  $ ls _build/default/

Copy from a generated directory somewhere else
----------------------------------------------

  $ rm -f dune
  $ mkdir a b
  $ cat >a/dune <<EOF
  > (rule
  >  (target (dir foo))
  >  (deps (sandbox always))
  >  (action (system "mkdir foo && touch foo/x foo/y foo/z")))
  > EOF

  $ cat >b/dune <<EOF
  > (copy_files ../a/foo/*)
  > EOF

  $ dune build b

  $ ls _build/default/b
  x
  y
  z

Copy from an already-promoted directory target
----------------------------------------------

When a promoted directory target already exists in the source tree,
copy_files must still copy the regenerated directory target contents rather
than stale promoted files.

  $ mkdir promoted-copy; cd promoted-copy
  $ make_directory_targets_project 3.0
  $ mkdir a b
  $ cat >a/dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (deps spec (sandbox always))
  >  (target (dir promoted))
  >  (action
  >   (bash "mkdir promoted; for f in $(cat spec); do echo $f > promoted/$f; done")))
  > EOF
  $ cat >b/dune <<'EOF'
  > (copy_files ../a/promoted/*)
  > EOF
  $ echo "keep old" > a/spec
  $ dune build b
  $ ls _build/default/b | sort
  keep
  old

  $ echo "keep fresh" > a/spec
  $ echo stale > a/promoted/stale
  $ dune build b
  $ ls _build/default/b | sort
  fresh
  keep
  $ test ! -e a/promoted/old
  $ test ! -e a/promoted/stale
