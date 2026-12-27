A failed restore must remove the whole directory tree before the rule runs
again. Use an unsandboxed action so that the first mkdir fails if anything
has been left behind.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_TRACE=cache
  $ make_directory_targets_project 3.10
  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir output))
  >  (deps (sandbox none))
  >  (action
  >   (bash "\| set -e
  >         "\| mkdir output
  >         "\| echo first > output/a
  >         "\| mkdir -p output/sub/empty
  >         "\| echo second > output/sub/b
  > )))
  > EOF
  $ check_output () {
  >   cat _build/default/output/a _build/default/output/sub/b
  >   test -d _build/default/output/sub/empty
  > }

Remove the nested file. Dune should roll back the partial restore, rebuild
the directory target, and refill the missing cache entry so a subsequent
build hits the cache.

  $ dune build output
  $ entry=$(dune_cmd find-file-by-contents-regexp "$DUNE_CACHE_ROOT/db/files" second)
  $ chmod u+w "$entry" && rm "$entry"
  $ rm -rf _build && dune build output
  $ dune trace cat | jq_dune -s 'cacheMissesMatching("output") | select(.name == "miss")'
  {
    "name": "miss",
    "target": "_build/default/output",
    "reason": "not found in cache"
  }
  $ rm -rf _build && dune build output
  $ dune trace cat | jq_dune -s 'cacheHitsMatching("output")'
  {
    "name": "hit",
    "target": "_build/default/output"
  }
  $ check_output
  first
  second

In copy mode a directory in place of a cached file causes an I/O error.
Dune should report the reason in the trace and rebuild from scratch.

  $ export DUNE_CACHE_STORAGE_MODE=copy
  $ chmod u+w "$entry" && rm "$entry" && mkdir "$entry"
  $ rm -rf _build && dune build output
  $ dune trace cat | jq_dune -s 'cacheMissesMatching("output") | select(.name == "miss")'
  {
    "name": "miss",
    "target": "_build/default/output",
    "reason": "error: Failure(\"cache entry is a directory\")"
  }
  $ check_output
  first
  second
