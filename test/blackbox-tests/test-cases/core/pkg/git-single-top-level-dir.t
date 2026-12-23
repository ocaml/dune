Checking out a git source whose repository contains a single top-level
directory must preserve that directory instead of stripping it as if it were a
tarball wrapper directory.

  $ mkdir -p repo/src
  $ echo hello > repo/src/hello.txt
  $ git -C repo init -q
  $ git -C repo config user.name test
  $ git -C repo config user.email test@example.com
  $ git -C repo add src/hello.txt
  $ git -C repo commit -q -m init

  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 1.0.0)
  > (source (fetch (url git+file://$PWD/repo)))
  > (build (run cat src/hello.txt))
  > EOF

  $ build_pkg foo
  File "dune.lock/foo.pkg", line 3, characters 12-15:
  3 | (build (run cat src/hello.txt))
                  ^^^
  Error: Logs for package foo
  cat: src/hello.txt: No such file or directory
  
  [1]
