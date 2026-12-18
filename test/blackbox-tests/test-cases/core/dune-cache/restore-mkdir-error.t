A Unix_error raised by [Path.mkdir_p] while restoring a directory target from
the shared cache should be treated as a cache miss rather than crashing the
build.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE_STORAGE_MODE=copy

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target d)
  >  (action (write-file d hello)))
  > EOF

  $ dune build d
  $ digest=$(find "$DUNE_CACHE_ROOT/db/files/v4" -mindepth 2 -type f -exec grep -lx 'hello' {} + | xargs basename)
  $ meta=$(find "$DUNE_CACHE_ROOT/db/meta/v5" -mindepth 2 -type f -exec grep -l "1:d32:$digest" {} +)
  $ chmod u+w "$meta"
  $ printf '((8:metadata)(5:files(1:d32:%s)(5:d/sub5:<dir>)))' "$digest" > "$meta"

  $ rm -rf _build
  $ dune build d 2>&1 | censor
  File "dune", lines 1-3, characters 0-49:
  1 | (rule
  2 |  (target d)
  3 |  (action (write-file d hello)))
  Error: mkdir(_build/default/d/sub): Not a directory
  [1]
