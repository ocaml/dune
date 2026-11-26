Changing only the HTTP mirror URL of a checksum-verified extra-source file
should not re-download the file.

  $ export DUNE_TRACE=+cache
  $ make_dune_project 3.26
  $ make_lockdir
  $ echo first > a
  $ echo second > b
  $ file_hash=$(sha256sum a | cut -d' ' -f1)
  $ checksum="(checksum sha256=$file_hash)"
  $ write_fetched_pkg() {
  >   make_lockpkg foo <<EOF
  > (version 1)
  > (extra_sources (a (fetch (url $1) $2)) (b (copy $PWD/b)))
  > (build (system "true"))
  > EOF
  > }
  $ downloads() {
  >   dune trace cat | jq -cs '
  >     [ .[]
  >       | select(.cat == "process" and .name == "start")
  >       | select(any(.args.process_args[]?;
  >           startswith("http://localhost:")))
  >       | .args.prog | split("/") | last | select(. == "curl")
  >     ]
  >   '
  > }
  $ fetch_misses() {
  >   dune trace cat | jq -cs '
  >     [ .[]
  >       | select(.cat == "cache" and .name == "workspace_local_miss")
  >       | select(.args.target | contains("/extra_source/a")
  >           or startswith("_build/_fetch/")
  >           or contains("/.dune-source/"))
  >       | .args.reason | split(":")[0]
  >     ]
  >   '
  > }

Matching checksums identify identical HTTP extra-source files, but changing only
the mirror URL currently re-runs curl.

  $ printf 'a\na\n' > fake-curls
  $ write_fetched_pkg http://localhost:1/a "$checksum"
  $ build_pkg foo
  $ downloads
  ["curl"]
  $ write_fetched_pkg http://localhost:2/a "$checksum"
  $ build_pkg foo
  $ downloads
  ["curl"]

Without a checksum, different URLs must still re-download.

  $ printf 'a\na\n' >> fake-curls
  $ write_fetched_pkg http://localhost:3/a ''
  $ build_pkg foo
  $ downloads
  ["curl"]
  $ write_fetched_pkg http://localhost:4/a ''
  $ build_pkg foo
  $ downloads
  ["curl"]

Changed checksums must still be verified rather than satisfied by an old fetch.

  $ echo a >> fake-curls
  $ write_fetched_pkg http://localhost:5/a \
  >   "(checksum sha256=$(printf '%064d' 0))"
  $ build_pkg foo > checksum-output 2>&1
  [1]
  $ grep -q 'Invalid checksum' checksum-output

Checked local files are not HTTP mirrors. Moving identical bytes to another
local URL still invalidates the fetch action.

  $ cp a local-copy
  $ write_fetched_pkg "file://$PWD/a" "$checksum"
  $ build_pkg foo
  $ write_fetched_pkg "file://$PWD/local-copy" "$checksum"
  $ build_pkg foo
  $ fetch_misses
  ["rule or dependencies changed"]

Main archives also retain URL identity, even with identical checksums. They are
unpacked as directories, unlike extra-source files.

  $ mkdir src
  $ echo source > src/input
  $ tar cf src.tar src
  $ archive_hash=$(sha256sum src.tar | cut -d' ' -f1)
  $ printf 'src.tar\nsrc.tar\n' >> fake-curls
  $ write_source_pkg() {
  >   make_lockpkg foo <<EOF
  > (version 1)
  > (source (fetch (url $1) $2))
  > (extra_sources (a (copy $PWD/a)) (b (copy $PWD/b)))
  > (build (system "true"))
  > EOF
  > }
  $ write_source_pkg http://localhost:6/src.tar \
  >   "(checksum sha256=$archive_hash)"
  $ build_pkg foo
  $ downloads
  ["curl"]
  $ write_source_pkg http://localhost:7/src.tar \
  >   "(checksum sha256=$archive_hash)"
  $ build_pkg foo
  $ downloads
  ["curl"]

Git revisions remain distinct sources even when their tracked trees match.

  $ cp -R src git-src
  $ git -C git-src init --quiet
  $ git -C git-src add .
  $ git -C git-src commit --quiet -m initial
  $ first=$(git -C git-src rev-parse HEAD)
  $ git -C git-src commit --quiet --allow-empty -m same-tree
  $ second=$(git -C git-src rev-parse HEAD)
  $ git -C git-src diff --exit-code "$first" "$second"
  $ write_source_pkg "git+file://$PWD/git-src#$first" ''
  $ build_pkg foo
  $ write_source_pkg "git+file://$PWD/git-src#$second" ''
  $ build_pkg foo
  $ fetch_misses
  ["never seen this target before","rule or dependencies changed"]
