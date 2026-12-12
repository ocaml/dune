Only the newest non-avoid-version release in opam version order is selected,
even when an older release is cached or a higher version has avoid-version.
Single outer archive directories are stripped, dune-file and safe in-archive
symlinks are copied, and releases sharing an archive are fetched and stored
once under a representative release.

  $ unset RIPGREP_CONFIG_PATH
  $ mkdir -p tree/src tree/.ci tree/alt tree/linked tree/broken tree/escape tree/ro bin corpus/demo.9/src
  $ echo obsolete > corpus/demo.9/src/dune
  $ printf '(library (name demo))\r\n' > tree/src/dune
  $ printf '(lang dune 3.25)\n' > tree/dune-project
  $ cp tree/dune-project tree/.ci/dune-workspace
  $ echo '(library (name alt))' > tree/alt/dune-file
  $ echo 'included Dune fragment' > tree/dune.inc
  $ echo 'not a Dune file' > tree/src/demo.ml
  $ echo '(library (name readonly))' > tree/ro/dune
  $ chmod 0444 tree/ro/dune
  $ ln -s ../src/dune tree/linked/dune
  $ ln -s does-not-exist tree/broken/dune
  $ ln -s ../../../outside tree/escape/dune
  $ tar -cf package.tar tree
  $ chmod 0644 tree/ro/dune
  $ hash=$(md5sum package.tar | cut -d ' ' -f 1)
  $ printf '%s\n' package.tar > fake-curls
  $ cp ../../test/blackbox-tests/utils/curl bin/curl-fixture
  $ cp bin/curl-fixture bin/curl
  $ export PATH="$PWD/bin:$PATH"
  $ mkrelease () {
  >   dir="$1/packages/${2%%.*}/$2"
  >   mkdir -p "$dir"
  >   cat > "$dir/opam" <<EOF
  > opam-version: "2.0"
  > url {
  >   src: "http://localhost:$3/package.tar"
  >   checksum: "md5=$4"
  > }
  > EOF
  > }
  $ for release in demo.9 demo.10 peer.1; do mkrelease repo "$release" 1 "$hash"; done
  $ mkrelease repo demo.11~alpha1 99 "$hash"
  $ echo 'flags: [ avoid-version ]' >> repo/packages/demo/demo.11~alpha1/opam
  $ mkdir -p repo/packages/conf/conf.1
  $ echo 'opam-version: "2.0"' > repo/packages/conf/conf.1/opam
  $ ./opam_dune_search.exe sync --repo repo --output corpus
  Selected 2 releases in 1 archive groups
  Processed 1/1 archive groups
  0 failed; Dune files: corpus
  $ cmp tree/src/dune corpus/demo.10/src/dune
  $ cmp tree/alt/dune-file corpus/demo.10/alt/dune-file
  $ cmp tree/src/dune corpus/demo.10/linked/dune
  $ test ! -e corpus/demo.10/src/demo.ml
  $ test ! -e corpus/demo.10/broken/dune
  $ test ! -e corpus/demo.10/escape/dune
  $ test ! -e corpus/peer.1
  $ tr '\t' ' ' < corpus.state/manifest.tsv
  demo.10 demo.10,peer.1
  $ tr '\t' ' ' < corpus.state/gaps.tsv
  conf.1 no source URL
  $ wc -l < already-served | tr -d ' '
  1

The arguments after -- are ripgrep arguments, including option-only queries.
Shared archives are searched once, and filtering by a sibling package reuses
the cached representative without re-downloading or clobbering gaps.tsv.

  $ ./opam_dune_search.exe search --repo repo --output corpus -- --files -g dune-project
  corpus/demo.10/dune-project
  $ ./opam_dune_search.exe search --repo repo --output corpus -- -q -g dune obsolete
  [1]
  $ ./opam_dune_search.exe search --repo repo --output corpus --package 'peer*' -- --files -g dune-project
  corpus/demo.10/dune-project
  $ tr '\t' ' ' < corpus.state/gaps.tsv
  conf.1 no source URL
  $ wc -l < already-served | tr -d ' '
  1

Cached archive directories share an rg process, and package filters apply
before searching.

  $ mkdir -p other/src
  $ echo '(lang dune 3.25)' > other/dune-project
  $ echo '(library (name other))' > other/src/dune
  $ tar -cf other.tar other
  $ other_hash=$(md5sum other.tar | cut -d ' ' -f 1)
  $ mkrelease repo other.1 2 "$other_hash"
  $ echo other.tar >> fake-curls
  $ ./opam_dune_search.exe sync --repo repo --output corpus
  Selected 3 releases in 2 archive groups
  Processed 2/2 archive groups
  0 failed; Dune files: corpus
  $ export REAL_RG=$(command -v rg)
  $ cat > bin/rg <<'EOF'
  > #!/bin/sh
  > case "$*" in
  >   *corpus/*) echo called >> rg-calls ;;
  > esac
  > exec "$REAL_RG" "$@"
  > EOF
  $ chmod +x bin/rg
  $ ./opam_dune_search.exe search --repo repo --output corpus -- --files -g dune-project | sort
  corpus/demo.10/dune-project
  corpus/other.1/dune-project
  $ wc -l < rg-calls | tr -d ' '
  1
  $ ./opam_dune_search.exe search --repo repo --output corpus --package 'ot*' -- --files -g dune-project
  corpus/other.1/dune-project
  $ rm bin/rg

Invalid ripgrep flags fail before downloading any uncached archives, and
--no-sync searches only cached archives without network requests.

  $ mkdir -p slow/src
  $ echo '(library (name slow))' > slow/src/dune
  $ tar -cf slow.tar slow
  $ slow_hash=$(md5sum slow.tar | cut -d ' ' -f 1)
  $ mkrelease repo slow.1 3 "$slow_hash"
  $ echo slow.tar >> fake-curls
  $ ./opam_dune_search.exe search --repo repo --output corpus -- --definitely-not-a-flag foo 2>/dev/null
  [2]
  $ wc -l < already-served | tr -d ' '
  2
  $ ./opam_dune_search.exe search --no-sync --repo repo --output corpus -- --files -g dune-project 2>no-sync.err | sort
  corpus/demo.10/dune-project
  corpus/other.1/dune-project
  $ cat no-sync.err
  Skipped 1 uncached releases (--no-sync)
  $ wc -l < already-served | tr -d ' '
  2

A slow download waits for a cached match to appear on stdout. The cached
search in turn waits for the slow download to start. Both must make progress
before the search can finish.

  $ rm bin/curl
  $ cat > bin/curl <<'EOF'
  > #!/bin/sh
  > case "$*" in
  >   *localhost:3/*)
  >     touch slow-started
  >     for i in $(seq 100); do
  >       if test -f allow-slow; then break; fi
  >       sleep 0.1
  >     done
  >     test -f allow-slow || exit 7
  >     ;;
  > esac
  > exec curl-fixture "$@"
  > EOF
  $ cat > bin/mark-search <<'EOF'
  > #!/bin/sh
  > for i in $(seq 100); do
  >   if test -f slow-started; then break; fi
  >   sleep 0.1
  > done
  > test -f slow-started && cat "$1"
  > EOF
  $ chmod +x bin/curl bin/mark-search
  $ ./opam_dune_search.exe search --repo repo --output corpus --jobs 2 -- -n -g dune --pre mark-search 'library' |
  > while IFS= read -r line; do
  >   case "$line" in corpus/demo.10/*) touch allow-slow ;; esac
  >   printf '%s\n' "$line" | tr -d '\r'
  > done | sort
  corpus/demo.10/linked/dune:1:(library (name demo))
  corpus/demo.10/ro/dune:1:(library (name readonly))
  corpus/demo.10/src/dune:1:(library (name demo))
  corpus/other.1/src/dune:1:(library (name other))
  corpus/slow.1/src/dune:1:(library (name slow))

If a new latest release has no source, do not fall back to its predecessor.

  $ mkdir -p repo/packages/other/other.2
  $ echo 'opam-version: "2.0"' > repo/packages/other/other.2/opam
  $ ./opam_dune_search.exe search --repo repo --output corpus -- --files -g dune-project | sort
  corpus/demo.10/dune-project
  $ grep '^other.2' corpus.state/gaps.tsv | tr '\t' ' '
  other.2 no source URL

A failed download is skipped on subsequent searches (avoiding repeated stalls
and exit code 2), and retried on the next sync.

  $ mkrelease retry-repo broken.1 4 "$hash"
  $ ./opam_dune_search.exe sync --repo retry-repo --output retry
  Selected 1 releases in 1 archive groups
  Processed 1/1 archive groups
  1 failed; Dune files: retry
  [1]
  $ cut -f1 retry.state/gaps.tsv
  broken.1
  $ test ! -e retry/broken.1
  $ ./opam_dune_search.exe search --repo retry-repo --output retry -- -q 'demo'
  Skipped 1 previously failed releases (run sync to retry); see retry.state/gaps.tsv
  [1]
  $ cut -f1 retry.state/gaps.tsv
  broken.1
  $ echo package.tar >> fake-curls
  $ ./opam_dune_search.exe sync --repo retry-repo --output retry
  Selected 1 releases in 1 archive groups
  Processed 1/1 archive groups
  0 failed; Dune files: retry
  $ cmp tree/src/dune retry/broken.1/src/dune

Without --repo and without a cached public index, --no-sync reports an error
instead of accessing the network.

  $ ./opam_dune_search.exe search --no-sync --output empty-cache -- --files
  Error: No cached opam index found. Run sync or search without --no-sync
  first, or pass --repo.
  [2]

Relative paths outside the current working directory work for --repo and
--output, and --jobs 1 works cleanly on cached + pending releases.

  $ mkdir -p subdir
  $ (cd subdir && ../opam_dune_search.exe search --no-sync --repo ../retry-repo --output ../retry -- --files -g dune-project) | grep -o 'broken.1/dune-project'
  broken.1/dune-project
  $ ./opam_dune_search.exe search --jobs 1 --repo retry-repo --output retry -- --files -g dune-project
  retry/broken.1/dune-project

Extra basenames are opt-in and use a separate cache. Repeating the same globs
in a different order uses the completed download.

  $ mkrelease retry-repo broken.1 5 "$hash"
  $ echo package.tar >> fake-curls
  $ ./opam_dune_search.exe search --repo retry-repo --output retry --include dune.inc --include '*.ml' -- --files | cut -d/ -f3- | sort
  broken.1/.ci/dune-workspace
  broken.1/alt/dune-file
  broken.1/dune-project
  broken.1/dune.inc
  broken.1/linked/dune
  broken.1/ro/dune
  broken.1/src/demo.ml
  broken.1/src/dune
  $ ./opam_dune_search.exe search --repo retry-repo --output retry --include '*.ml' --include dune.inc --include '*.ml' -- -q 'included Dune fragment'
  $ ./opam_dune_search.exe search --repo retry-repo --output retry -- --files | sort
  retry/broken.1/.ci/dune-workspace
  retry/broken.1/alt/dune-file
  retry/broken.1/dune-project
  retry/broken.1/linked/dune
  retry/broken.1/ro/dune
  retry/broken.1/src/dune
  $ wc -l < already-served | tr -d ' '
  5
