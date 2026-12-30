When a watched directory is moved, dune must forget what it knew about its
contents.

The rule depends on a file outside the workspace. It also depends on a file
next to the directory, so that dune watches the directory's parent and sees the
moves:

  $ make_dune_project 3.0
  $ ext=$(mktemp -d)
  $ touch $ext/b
  $ mkdir $ext/a
  $ echo original > $ext/a/x
  $ cat > dune <<EOF
  > (rule (target y) (deps $ext/b $ext/a/x) (action (system "cat $ext/a/x > y")))
  > EOF
  $ start_dune
  $ build y
  Success
  $ cat _build/default/y
  original

Replace the directory by moving another one in its place:

  $ mkdir $ext/a.new
  $ echo swapped > $ext/a.new/x
  $ mv $ext/a $ext/a.old
  $ mv $ext/a.new $ext/a

BUG: dune still uses what it knew about the contents of the old directory:

  $ build y
  Success
  $ cat _build/default/y
  original

  $ stop_dune_quiet
