Storing a directory target containing a read-only (0555) subdirectory in the
shared cache under hardlink mode should deduplicate files and store cache
metadata so subsequent builds hit the cache.

  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_STORAGE_MODE=hardlink

  $ make_dune_project 3.24

  $ export RUNS=$(mktemp)
  $ cat > dune <<'EOF'
  > (rule
  >  (target seed)
  >  (action (write-file seed "same-content\n")))
  > 
  > (rule
  >  (targets (dir out))
  >  (action
  >   (bash
  >    "\| echo run >> \"$RUNS\"
  >    "\| mkdir -p out/ro
  >    "\| printf 'same-content\n' > out/ro/file
  >    "\| chmod 555 out/ro
  >   )))
  > EOF

Populate the cache with `same-content\n` first so storing `out/ro/file` takes
the hardlink deduplication path:

  $ dune build seed

Now build `out`.

CR: `Dune_cache.Shared.prepare_dir` only ensures execute permissions on
directories, not write permissions, so `deduplicate_target`'s `rename` into
`out/ro` fails with `EACCES`. As a result, `out/ro/file` is not hardlinked and
cache metadata is not stored:

  $ dune build out
  $ is_linked _build/default/out/ro/file
  not linked
  $ wc -l < "$RUNS" | tr -d ' '
  1

After `dune clean`, rebuilding `out` should be a cache hit rather than re-running
the rule:

  $ dune clean
  $ dune build out
  $ wc -l < "$RUNS" | tr -d ' '
  2
