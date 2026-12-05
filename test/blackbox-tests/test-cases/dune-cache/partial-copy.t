A restore from the shared cache that fails partway must not leave a partial
target in the build directory.

The failure is injected with a file size limit: the cache entry is 2 MiB and
the restoring process may write less.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_STORAGE_MODE=copy
  $ export DUNE_CACHE_ROOT=$PWD/cache

  $ make_dune_project 3.0
  $ cat > dune <<'EOD'
  > (rule
  >  (target big)
  >  (action
  >   (system "if [ -z \"$SECOND_RUN\" ]; then head -c 2097152 /dev/zero > big; else exit 1; fi")))
  > EOD

Fill the cache.

  $ dune build ./big
  $ dune_cmd stat size _build/default/big
  2097152

Restore it under a size limit. The copy fails, the restore counts as a miss,
and the rule runs again (and fails, by design of this test).

  $ rm -rf _build
  $ (trap '' XFSZ; ulimit -f 1024; SECOND_RUN=1 dune build ./big 2>&1 | grep -c 'exit 1')
  1
  [1]

The failed restore left nothing behind.

  $ dune_cmd exists _build/default/big
  false


The same with the restore in a background thread.

  $ rm -rf _build
  $ (trap '' XFSZ; ulimit -f 1024; DUNE_CONFIG__BACKGROUND_CACHE_RESTORE=enabled SECOND_RUN=1 dune build ./big 2>&1 | grep -c 'exit 1')
  1
  [1]
  $ dune_cmd exists _build/default/big
  false
