Test basic cache store/restore functionality in the [copy] mode.

Dune supports setting the cache directory in two ways, via the [XDG_CACHE_HOME]
variable, and via the [DUNE_CACHE_ROOT] variable. Here we test the former.

  $ export XDG_CACHE_HOME=$PWD/.xdg-cache
  $ setup_xdg_runtime_dir

  $ setup_basic_shared_cache_project copy

Test that after the build, the files in the build directory have the hard link
count of 1, because they are not shared with the corresponding cache entries.

Build target1 with cache tracing enabled. We expect to see both workspace-local
and shared cache misses, because we've never built target1 before.

  $ export DUNE_TRACE=cache
  $ dune build --config-file=config target1

All cache metadata is read-only.

  $ find .xdg-cache/dune/db/meta -type f \
  >   -exec dune_cmd stat permissions {} \; | cut -c1 | sort -u
  4

Verify we see cache miss events for the generated target in the trace:

  $ dune trace cat | jq_dune -s 'cacheMissesMatching("target1")'
  {
    "name": "workspace_local_miss",
    "target": "_build/default/target1",
    "reason": "never seen this target before"
  }
  {
    "name": "miss",
    "target": "_build/default/target1",
    "reason": "not found in cache"
  }
  $ dune trace cat | jq_dune -s '
  > [ .[] | cacheMisses | select((.args.target // .args.head) == "_build/default/source") ]
  > | length'
  0

  $ dune_cmd stat hardlinks _build/default/source
  1
  $ dune_cmd stat hardlinks _build/default/target1
  1
  $ dune_cmd stat hardlinks _build/default/target2
  1
  $ dune_cmd exists _build/default/beacon
  true

Test that rebuilding works. Now we expect to see only workspace-local cache
misses, because we've cleaned _build/default but not the shared cache.

  $ rm -rf _build/
  $ dune build --config-file=config target1

Verify we see only workspace-local miss events for the generated target (shared
cache hits should not appear as misses):

  $ dune trace cat | jq_dune -s 'cacheMissesMatching("target1")'
  {
    "name": "workspace_local_miss",
    "target": "_build/default/target1",
    "reason": "never seen this target before"
  }
  $ dune trace cat | jq_dune -s '
  > [ .[] | cacheMisses | select((.args.target // .args.head) == "_build/default/source") ]
  > | length'
  0

  $ dune_cmd stat hardlinks _build/default/source
  1
  $ dune_cmd stat hardlinks _build/default/target1
  1
  $ dune_cmd stat hardlinks _build/default/target2
  1
  $ dune_cmd exists _build/default/beacon
  false
  $ cat _build/default/source
  \_o< COIN
  $ cat _build/default/target1
  \_o< COIN
  $ cat _build/default/target2
  \_o< COIN
  \_o< COIN

Test that the zero build is indeed a zero build (nothing should be rebuilt).
No cache misses should appear in the trace.

  $ dune build --config-file=config target1

  $ dune trace cat | jq_dune -s '[ .[] | cacheMisses ] | length'
  0

Test that the cache stores all historical build results.

  $ setup_shared_cache_history_project
  $ cp dune-v1 dune
  $ dune build --config-file=config t2
  running
  running
  $ cat _build/default/t2
  v1
  v1
  $ cp dune-v2 dune
  $ dune build --config-file=config t2
  running
  running
  $ cat _build/default/t2
  v2
  v2
  $ cp dune-v1 dune
  $ dune build --config-file=config t2
  $ cat _build/default/t1
  v1
  $ cat _build/default/t2
  v1
  v1

Test that executable permissions are restored from the shared cache.

  $ umask 022
  $ rm -rf .xdg-cache executable
  $ mkdir executable
  $ cat > executable/dune-project <<EOF
  > (lang dune 3.5)
  > EOF
  $ cat > executable/dune <<EOF
  > (rule
  >  (target tool)
  >  (action
  >   (progn
  >    (no-infer (with-stdout-to marker (echo ran)))
  >    (bash "echo '#!/bin/sh' > tool; chmod +x tool"))))
  > EOF

  $ (cd executable && dune build --cache=enabled --cache-storage-mode=copy tool)
  $ dune_cmd exists executable/_build/default/marker
  true
  $ dune_cmd stat permissions executable/_build/default/tool
  555

  $ rm -rf executable/_build
  $ (cd executable && dune build --cache=enabled --cache-storage-mode=copy tool)
  $ (cd executable && dune trace cat | jq_dune -s 'cacheHitsMatching("^_build/default/tool$")')
  {
    "name": "hit",
    "target": "_build/default/tool"
  }
  $ dune_cmd exists executable/_build/default/marker
  false
  $ dune_cmd stat permissions executable/_build/default/tool
  555

Test storing and restoring many independent rules concurrently into the same
directory in copy mode.

  $ rm -rf .xdg-cache concurrent
  $ mkdir concurrent
  $ cat > concurrent/dune-project <<EOF
  > (lang dune 3.5)
  > EOF
  $ i=1; while [ "$i" -le 32 ]; do
  >   printf '(rule (target f%02d) (action (progn (no-infer (with-stdout-to m%02d (echo ran))) (with-stdout-to %%{target} (echo "payload-%02d")))))\n' "$i" "$i" "$i"
  >   i=$((i + 1))
  > done > concurrent/dune

  $ (cd concurrent && dune build --cache=enabled --cache-storage-mode=copy @all)
  $ dune_cmd exists concurrent/_build/default/m01
  true
  $ dune_cmd exists concurrent/_build/default/m32
  true
  $ dune_cmd stat hardlinks concurrent/_build/default/f01
  1
  $ dune_cmd stat hardlinks concurrent/_build/default/f32
  1

  $ rm -rf concurrent/_build
  $ (cd concurrent && dune build --cache=enabled --cache-storage-mode=copy @all)
  $ (cd concurrent && dune trace cat | jq_dune -s '[ cacheHitsMatching("^_build/default/f[0-9]") ] | length')
  32
  $ dune_cmd exists concurrent/_build/default/m01
  false
  $ dune_cmd exists concurrent/_build/default/m32
  false
  $ dune_cmd stat hardlinks concurrent/_build/default/f01
  1
  $ dune_cmd stat hardlinks concurrent/_build/default/f32
  1
  $ cat concurrent/_build/default/f01
  payload-01
  $ cat concurrent/_build/default/f32
  payload-32

Test storing and restoring directory targets (including nested subdirectories
and executable files) concurrently in copy mode.

  $ rm -rf .xdg-cache dir-targets
  $ mkdir dir-targets
  $ cat > dir-targets/dune-project <<EOF
  > (lang dune 3.11)
  > (using directory-targets 0.1)
  > EOF
  $ cat > dir-targets/dune <<EOF
  > (rule
  >  (target (dir d1))
  >  (action
  >   (progn
  >    (no-infer (with-stdout-to m1 (echo ran)))
  >    (bash "mkdir -p d1/sub/nested && echo a1 > d1/a && echo b1 > d1/sub/nested/b && echo '#!/bin/sh' > d1/run && chmod +x d1/run"))))
  > (rule
  >  (target (dir d2))
  >  (action
  >   (progn
  >    (no-infer (with-stdout-to m2 (echo ran)))
  >    (bash "mkdir -p d2/sub && echo a2 > d2/a && echo b2 > d2/sub/b"))))
  > EOF

  $ (cd dir-targets && dune build --cache=enabled --cache-storage-mode=copy d1 d2)
  $ dune_cmd exists dir-targets/_build/default/m1
  true
  $ dune_cmd exists dir-targets/_build/default/m2
  true
  $ dune_cmd stat hardlinks dir-targets/_build/default/d1/sub/nested/b
  1
  $ dune_cmd stat permissions dir-targets/_build/default/d1/run
  555

  $ rm -rf dir-targets/_build
  $ (cd dir-targets && dune build --cache=enabled --cache-storage-mode=copy d1 d2)
  $ (cd dir-targets && dune trace cat | jq_dune -s '[ cacheHitsMatching("^_build/default/d[12]") ] | length')
  2
  $ dune_cmd exists dir-targets/_build/default/m1
  false
  $ dune_cmd exists dir-targets/_build/default/m2
  false
  $ dune_cmd stat hardlinks dir-targets/_build/default/d1/sub/nested/b
  1
  $ dune_cmd stat hardlinks dir-targets/_build/default/d2/sub/b
  1
  $ dune_cmd stat permissions dir-targets/_build/default/d1/run
  555
  $ cat dir-targets/_build/default/d1/a dir-targets/_build/default/d1/sub/nested/b dir-targets/_build/default/d2/a dir-targets/_build/default/d2/sub/b
  a1
  b1
  a2
  b2
