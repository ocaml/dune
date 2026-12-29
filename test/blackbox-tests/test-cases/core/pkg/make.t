Build a package with make

  $ mkdir foo
  $ cat >foo/Makefile <<EOF
  > .DEFAULT: foo
  > .PHONY: foo
  > foo: ; @echo running makefile
  > EOF
  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (build (run %{make}))
  > (source (copy $PWD/foo))
  > EOF
  $ build_pkg foo
  running makefile

A recipe can pass %{make} to a script. Prefer gmake, as Dune does when both exist,
so that the output doesn't depend on the system.

  $ for dir in first second third; do
  >   mkdir $dir
  >   printf '#!/bin/sh\necho "running %s"\n' $dir > $dir/gmake
  >   chmod +x $dir/gmake
  > done
  $ make_lockpkg script <<'EOF'
  > (version 0.0.1)
  > (build (run sh -c "echo \"given $1\"; \"$1\"" script %{make}))
  > EOF

CR: The script gets a path. On Windows, it has backslashes, which are lost when
a makefile runs $(MAKE) from a shell.

  $ PATH="$PWD/first:$PATH" build_pkg script
  given $TESTCASE_ROOT/first/gmake
  running first

Finding another make should rebuild the package.

  $ PATH="$PWD/second:$PATH" build_pkg script
  given $TESTCASE_ROOT/second/gmake
  running second

A make installed by a dependency comes first in PATH, so it should be used both
by Dune and by the script.

CR: It isn't used.

  $ make_lockpkg tool <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/third))
  > (install (run sh -c "mkdir -p \$1 && cp gmake \$1" install %{bin}))
  > EOF
  $ make_lockpkg user <<'EOF'
  > (version 0.0.1)
  > (depends tool)
  > (build
  >  (progn
  >   (run %{make})
  >   (run sh -c "\"$1\"" script %{make})))
  > EOF
  $ PATH="$PWD/first:$PATH" build_pkg user
  running first
  running first
