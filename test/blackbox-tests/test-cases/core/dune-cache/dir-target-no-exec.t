Check that a directory target created without +x permission is still stored in
the shared cache.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/dune-cache

  $ cat > dune-project <<EOF
  > (lang dune 3.0)
  > (using directory-targets 0.1)
  > EOF

  $ cat > dune <<EOF
  > (rule
  >  (targets (dir output))
  >  (action
  >   (bash "echo running; mkdir output; echo hello > output/file; chmod 0644 output")))
  > EOF

First build populates the cache.

  $ dune build output
  running

Second build after removing _build should restore from the shared cache without
re-running the rule.

  $ rm -rf _build
  $ dune build output
  running
  $ cat _build/default/output/file
  hello
