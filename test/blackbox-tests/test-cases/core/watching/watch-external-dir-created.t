When watching `a/b/c`, if it does not exist, we watch `a/b` to notice its
creation. If `a/b` does not exist, we watch nothing. The closest existing
ancestor must be watched instead to ensure we notice the file appearing.

The rule depends on a file outside the workspace, in a directory that does not
exist yet:

  $ make_dune_project 3.0
  $ ext=$(mktemp -d)
  $ cat > dune <<EOF
  > (rule (target y) (deps $ext/a/x) (action (system "cat $ext/a/x > y")))
  > EOF
  $ start_dune
  $ build y
  Failure
  [1]

Create the directory, with the file.

BUG: dune watches the parent of the directory and sees the directory appear,
but that only invalidates the directory itself, not the file under it. The file
is never read again, and the directory is never watched:

  $ mkdir $ext/a
  $ echo created > $ext/a/x
  $ build y
  Failure
  [1]

  $ stop_dune_quiet
