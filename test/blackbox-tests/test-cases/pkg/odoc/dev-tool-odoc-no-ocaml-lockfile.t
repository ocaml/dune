Installing odoc requires a compiler in the project lock directory.

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > 
  > (package
  >  (name foo)
  >  (allow_empty))
  > EOF

  $ make_lockdir

  $ dune tools install odoc
  Error: No compiler declared in the lockfile
  Hint: Add a dependency on a compiler to one of the packages in dune-project
  and then run 'dune build'
  [1]
