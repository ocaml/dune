Restoring a target from the shared cache in copy mode can fail partway, for
example when the disk is full. The failure is injected here with a file size
limit: the cached target is 2 MiB and the restoring process may write 1 MiB
(`ulimit -f` counts 1024-byte blocks in bash, the shell of these tests).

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

Restore it under the limit. If the rule ran again it would exit with code 1,
so the output shows whether it ran.

  $ rm -rf _build
  $ (trap '' XFSZ; ulimit -f 1024; SECOND_RUN=1 dune build ./big)
  File "dune", lines 1-4, characters 0-124:
  1 | (rule
  2 |  (target big)
  3 |  (action
  4 |   (system "if [ -z \"$SECOND_RUN\" ]; then head -c 2097152 /dev/zero > big; else exit 1; fi")))
  Command exited with code 1.
  [1]

The failed copy counts as a cache miss, the rule runs again, and no partial
target stays in the build directory.

  $ dune_cmd exists _build/default/big
  false
