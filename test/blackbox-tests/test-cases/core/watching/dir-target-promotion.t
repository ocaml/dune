Test directory target promotion in file-watching mode.

  $ echo '(lang dune 3.0)' > dune-project
  $ mkdir test; cd test
  $ make_dune_project 3.26
  $ cat > dune <<EOF
  > (rule
  >  (mode promote)
  >  (deps src (sandbox always))
  >  (targets (dir d1))
  >  (action (system "mkdir -p d1/d2; cp src d1/a; cp src d1/b; cp src d1/d2/c")))
  > EOF

  $ echo -n "*" > src
  $ start_dune

  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  ***

Change [src] and rebuild.

  $ echo -n "+" > src
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Remove a file and rebuild.

  $ rm d1/a
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Remove a directory and rebuild.

  $ rm -rf d1/d2
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Modify a file and rebuild.

  $ dune_cmd stat permissions d1/b
  644
  $ chmod +w d1/b
  $ echo -n "*" > d1/b
  $ cat d1/a d1/b d1/d2/c
  +*+
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Replace a directory with a file and rebuild.

  $ rm -rf d1/d2
  $ touch d1/d2
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Replace a file with a directory and rebuild.

  $ rm d1/b
  $ mkdir -p d1/b
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++

Add some unexpected files and directories and check that Dune deletes them.

  $ mkdir -p d1/unexpected-dir-1
  $ mkdir -p d1/d2/unexpected-dir-2
  $ touch d1/unexpected-file-1
  $ touch d1/unexpected-dir-1/unexpected-file-2
  $ touch d1/d2/unexpected-file-3
  $ build d1
  Success
  $ cat d1/a d1/b d1/d2/c
  +++
  $ ls d1 | grep unexpected
  [1]
  $ ls d1/d2 | grep unexpected
  [1]

We're done.

  $ stop_dune_quiet

Now test file-system events generated during directory target promotion.

  $ rm -rf d1
  $ export DUNE_TRACE=cache
  $ start_dune
  $ build d1
  Success

  $ stop_dune > /dev/null

Show that Dune ignores the initial "dune-workspace" events (injected by Dune).

  $ dune trace cat | jq_dune 'cacheEvent("dune-workspace")'
  {
    "cache_type": "dir_contents",
    "path": "dune-workspace",
    "result": "skipped"
  }
  {
    "cache_type": "file_digest",
    "path": "dune-workspace",
    "result": "skipped"
  }
  {
    "cache_type": "path_stat",
    "path": "dune-workspace",
    "result": "unchanged"
  }

Dune correctly notices that the contents of . changed because [d1] was created.

  $ dune trace cat | jq_dune 'cacheEvent(".")'
  {
    "cache_type": "dir_contents",
    "path": ".",
    "result": "changed"
  }
  {
    "cache_type": "file_digest",
    "path": ".",
    "result": "skipped"
  }
  {
    "cache_type": "path_stat",
    "path": ".",
    "result": "unchanged"
  }


Because [Target_promotion] creates [d1] without populating [path_stat],
self-generated events on [d1] skip [path_stat] instead of reporting a spurious
change. The [dir_contents] cache may be unchanged, or skipped while a
force-update has evicted its entry. In either case, it must not report a change.

  $ dune trace cat | jq_dune '
  > cacheEvent("d1")
  > | if .cache_type == "dir_contents"
  >   then { cache_type, path, changed: (.result == "changed") }
  >   else .
  >   end'
  {
    "cache_type": "dir_contents",
    "path": "d1",
    "changed": false
  }
  {
    "cache_type": "file_digest",
    "path": "d1",
    "result": "skipped"
  }
  {
    "cache_type": "path_stat",
    "path": "d1",
    "result": "skipped"
  }

Promoting [d1] finishes writing all files before subscribing to their digests,
so no spurious cache events are emitted for [d1/b].

  $ dune trace cat | jq_dune 'cacheEvent("d1/b")'
