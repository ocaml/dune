When a cached file reaches the hard link limit, Dune copies it to a fresh
inode and retries. Inject EMLINK on links to that file so the test does
not depend on the filesystem's link limit.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_TRACE=cache
  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target out)
  >  (action (bash "echo contents > out")))
  > EOF
  $ dune build out
  $ entry=$(dune_cmd find-file-by-contents-regexp "$DUNE_CACHE_ROOT/db/files" contents)
  $ mv _build/default/out old
  $ test old -ef "$entry"
  $ restore () {
  >   rm -rf _build
  >   strace -f -qq -o trace -P "$entry" -e trace=link,linkat \
  >     -e inject=link,linkat:error=EMLINK:when="$1" dune build out
  > }

The retry succeeds and the target is restored from the cache. Existing users
of the old inode keep their contents.

  $ restore 1
  $ dune trace cat | jq_dune -s 'cacheHitsMatching("out")'
  {
    "name": "hit",
    "target": "_build/default/out"
  }
  $ grep -c '(INJECTED' trace
  1
  $ test ! old -ef "$entry" && test _build/default/out -ef "$entry"
  $ cat old _build/default/out
  contents
  contents

If the retry also fails, the restore becomes a cache miss. The rule runs
again and leaves a usable cache entry.

  $ restore 1..2
  $ dune trace cat | jq_dune -s -r --arg entry "$entry" '
  >     cacheMissesMatching("out")
  >   | select(.name == "miss")
  >   | .reason | gsub("\\s+"; " ") | sub($entry; "$ENTRY") | rtrimstr(" ")'
  error: Error: Cache entry $ENTRY still has too many hard links after copying
  $ grep -c '(INJECTED' trace
  2
  $ rm -rf _build && dune build out
  $ dune trace cat | jq_dune -s 'cacheHitsMatching("out")'
  {
    "name": "hit",
    "target": "_build/default/out"
  }
  $ test _build/default/out -ef "$entry" && cat _build/default/out
  contents
