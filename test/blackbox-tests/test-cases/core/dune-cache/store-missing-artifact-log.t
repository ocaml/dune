When a missing artifact is re-stored while its metadata file already exists and
matches, [store_artifacts] should report [Stored] rather than [Already_present].

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE_STORAGE_MODE=copy
  $ export DUNE_TRACE=log

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target target)
  >  (action (write-file target hello)))
  > EOF

  $ dune build target
  $ hex=$(find "$DUNE_CACHE_ROOT/db/meta/v5" -mindepth 2 -type f -exec grep -l '6:target32:' {} + | xargs basename)
  $ rm -rf "$DUNE_CACHE_ROOT/db/files/v4"/* _build
  $ dune build target
  $ dune trace cat | jq_dune -r --arg hex "$hex" 'select(.cat == "log" and .args.hex == $hex) | .args.message'
  cache store skipped: already present
