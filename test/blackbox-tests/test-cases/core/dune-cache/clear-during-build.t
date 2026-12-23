If db/temp is removed during a build (for example by a concurrent `dune cache
clear`), subsequent cache stores should recreate it and still populate the
cache.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE_STORAGE_MODE=copy

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (action
  >   (bash "rm -rf \"$DUNE_CACHE_ROOT/db/temp\"; echo running; echo hello > a")))
  > EOF

  $ dune build a
  running

With a recreated temp dir, the second build should be a cache hit (no "running"):
  $ rm -rf _build
  $ dune build a
  running
