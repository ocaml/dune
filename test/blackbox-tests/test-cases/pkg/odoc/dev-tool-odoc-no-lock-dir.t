Installing odoc requires a compiler even if the project has no source lock dir.

Use a mock repository so project locking does not access the network.

  $ mkrepo
  $ setup_odoc_workspace

  $ cat > dune-project <<EOF
  > (lang dune 3.16)
  > 
  > (package
  >  (name foo)
  >  (allow_empty))
  > EOF

Project locking finds a solution, but it contains no compiler.

  $ test ! -e dune.lock
  $ dune tools install odoc
  Error: No compiler declared in the lockfile
  Hint: Add a dependency on a compiler to one of the packages in dune-project
  and then run 'dune build'
  [1]
  $ test -f _build/_private/default/.lock/dune.lock/lock.dune
