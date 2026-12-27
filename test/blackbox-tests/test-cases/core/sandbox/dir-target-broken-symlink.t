Sandboxed directory target extraction should detect a broken symlink already
present at the destination in _build instead of failing with raw rename ENOTDIR.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.11)
  > (using directory-targets 0.1)
  > EOF

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir d))
  >  (deps (sandbox always))
  >  (action (system "mkdir d && ln -s nonexistent ../../../default/d")))
  > EOF

  $ dune build d 2>&1 | sed -E 's#\.sandbox/[0-9a-f]+#.sandbox/$HASH#g'
  File "dune", lines 1-4, characters 0-119:
  1 | (rule
  2 |  (targets (dir d))
  3 |  (deps (sandbox always))
  4 |  (action (system "mkdir d && ln -s nonexistent ../../../default/d")))
  Error: Target _build/default/d of kind "symbolic link" already exists in the
  build directory
  Hint: delete this file manually or check the permissions of the parent
  directory of this file
  [1]
