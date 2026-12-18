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
  Warning: cache store error [$DIGEST1]: ((in_cache ((d
  $DIGEST2) (d/sub <dir>))) (computed ((d
  $DIGEST2)))) after executing action at dune:1
