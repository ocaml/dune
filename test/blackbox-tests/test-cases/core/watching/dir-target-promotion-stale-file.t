Removing stale files inside a promoted directory target should not populate
Fs_cache.dir_contents with the pre-deletion listing and trigger a spurious
dir_contents change event in watch mode.

  $ make_dune_project 3.26
  $ mkdir out
  $ echo stale > out/stale
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (targets (dir out))
  >  (action (bash "mkdir -p out && echo ok > out/a")))
  > EOF

  $ export DUNE_TRACE=cache
  $ start_dune
  $ build out
  Success
  $ with_timeout dune rpc flush-file-watcher --wait
  $ stop_dune_quiet
  $ test ! -e out/stale
  $ dune trace cat | jq_dune 'cacheEvent("out") | select(.cache_type == "dir_contents" and .result == "changed") | .result'
  "changed"
