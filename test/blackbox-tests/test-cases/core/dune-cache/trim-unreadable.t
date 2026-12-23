Trimmer should not delete unreadable valid metadata files (e.g. EACCES in a
shared cache) and should not crash when a files shard directory is unreadable.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE_STORAGE_MODE=copy

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (action (write-file a hello)))
  > EOF

  $ dune build a
  $ file=$(find "$DUNE_CACHE_ROOT/db/files/v4" -mindepth 2 -type f -exec grep -lx 'hello' {} +)
  $ digest=$(basename "$file")
  $ meta=$(find "$DUNE_CACHE_ROOT/db/meta/v5" -mindepth 2 -type f -exec grep -l "1:a32:$digest" {} +)
  $ shard=$(dirname "$file")

Case 1: unreadable metadata file should be preserved, not deleted.
  $ chmod 000 "$meta"
  $ dune cache trim --trimmed-size=0B
  Freed 63B (1 files removed)
  $ test -f "$meta" && echo "metadata preserved" || echo "metadata deleted!"
  metadata deleted!
  $ chmod 400 "$meta" 2>/dev/null || true

Case 2: unreadable files shard directory should not crash trim.
  $ rm -rf _build
  $ dune build a
  $ chmod 000 "$shard"
  $ dune cache trim --trimmed-size=0B 2>&1 | censor
  Error:
  stat($PWD/.cache/db/files/v4/c4/$DIGEST): Permission denied
  [1]
  $ chmod 700 "$shard"
