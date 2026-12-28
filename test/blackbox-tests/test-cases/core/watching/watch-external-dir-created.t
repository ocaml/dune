When watching `a/b/c`, if it does not exist, the closest existing ancestor must
be watched to ensure we notice the file appearing.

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

Create the directory, with the file. Dune notices it:

  $ mkdir $ext/a
  $ echo created > $ext/a/x
  $ build y
  Success
  $ cat _build/default/y
  created

If the directory first appears as a plain file, dune must keep waiting for
the directory:

  $ cat > dune <<EOF
  > (rule (target z) (deps $ext/b/x) (action (system "cat $ext/b/x > z")))
  > EOF
  $ touch $ext/b
  $ build z
  Failure
  [1]

BUG: dune watches the plain file instead, and does not notice it being replaced
by the directory:

  $ rm $ext/b
  $ mkdir $ext/b
  $ echo created > $ext/b/x
  $ build z
  Failure
  [1]
  $ cat _build/default/z
  cat: _build/default/z: No such file or directory
  [1]

  $ stop_dune_quiet
