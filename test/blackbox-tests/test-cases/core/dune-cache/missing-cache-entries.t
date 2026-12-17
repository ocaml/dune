Check that Dune cache can cope with missing file/metadata entries.

  $ export DUNE_CACHE_ROOT=$PWD/.cache

  $ cat > config <<EOF
  > (lang dune 2.1)
  > (sandboxing_preference none)
  > (cache enabled)
  > (cache-duplication copy)
  > (cache-transport direct)
  > EOF
  $ make_dune_project 2.1
  $ cat > dune <<EOF
  > (rule
  >   (deps source)
  >   (targets target)
  >   (action (bash "cat source source > target")))
  > (rule
  >   (deps source)
  >   (targets twin-a twin-b)
  >   (action (bash "echo twin-a-contents >> twin-a; echo twin-b-contents >> twin-b")))
  > EOF
  $ cat > source <<EOF
  > \_o< COIN
  > EOF

  $ dune build --config-file=config target twin-a twin-b
  $ cat _build/default/target
  \_o< COIN
  \_o< COIN
  $ cat _build/default/twin-a _build/default/twin-b
  twin-a-contents
  twin-b-contents

Delete the [files/v4] storage and test that Dune can cope with this.

  $ rm -rf _build "$DUNE_CACHE_ROOT"/db/files/v4/
  $ dune build --config-file=config target
  $ cat _build/default/target
  \_o< COIN
  \_o< COIN

Same but for the [meta/v5] storage.

  $ rm -rf _build "$DUNE_CACHE_ROOT"/db/meta/v5/
  $ dune build --config-file=config target
  $ cat _build/default/target
  \_o< COIN
  \_o< COIN

Now nuke the whole cache directory.

  $ rm -rf "$DUNE_CACHE_ROOT"
  $ rm -rf _build
  $ dune build --config-file=config target twin-a twin-b
  $ cat _build/default/target
  \_o< COIN
  \_o< COIN

Selectively delete just one of the set of targets.

  $ twin_b_entry=$(dune_cmd find-file-by-contents-regexp "$DUNE_CACHE_ROOT" "twin-b-contents")
  $ rm "$twin_b_entry"
  $ rm -r _build

  $ dune build --config-file=config twin-a
  $ cat _build/default/twin-a
  twin-a-contents
  $ cat _build/default/twin-b
  twin-b-contents

The metadata reader reports a missing file as not found.

  $ dune internal cache-metadata missing-metadata
  Error: cache metadata not found:
  $TESTCASE_ROOT/missing-metadata
  [1]

An existing directory is not a missing file. Report the actual IO error.
Populate it to avoid the binary reader's empty-file fast path.

  $ mkdir metadata-directory
  $ touch metadata-directory/entry
  $ dune internal cache-metadata metadata-directory
  Error: Failure("cache file is a directory")
  [1]

Malformed metadata paths and duplicate entries must be rejected as parse errors
rather than raising internal errors.

  $ key=00000000000000000000000000000000
  $ printf '((8:metadata)(5:files(4:/abs32:%s)))' "$key" > bad-abs
  $ dune internal cache-metadata bad-abs 2>&1 | head -n 3
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  [1]
  $ printf '((8:metadata)(5:files(9:../escape32:%s)))' "$key" > bad-escape
  $ dune internal cache-metadata bad-escape 2>&1 | head -n 3
  Error: path outside the workspace: ../escape from .
  [1]
  $ printf '((8:metadata)(5:files(0:32:%s)))' "$key" > bad-empty
  $ dune internal cache-metadata bad-empty 2>&1 | head -n 3
  {"files":[{"path":".","digest":"00000000000000000000000000000000"}]}
  $ printf '((8:metadata)(5:files(1:.32:%s)))' "$key" > bad-dot
  $ dune internal cache-metadata bad-dot 2>&1 | head -n 3
  {"files":[{"path":".","digest":"00000000000000000000000000000000"}]}
  $ printf '((8:metadata)(5:files(1:a32:%s)(1:a32:%s)))' "$key" "$key" > bad-dup
  $ dune internal cache-metadata bad-dup 2>&1 | head -n 3
  {"files":[{"path":"a","digest":"00000000000000000000000000000000"},{"path":"a","digest":"00000000000000000000000000000000"}]}

  $ target_meta=$(find "$DUNE_CACHE_ROOT/db/meta/v5" -type f -exec grep -l '6:target' {} +)
  $ chmod u+w "$target_meta"
  $ cp bad-dup "$target_meta"
  $ rm -rf _build
  $ dune build --config-file=config target 2>&1 | head -n 3
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  [1]
  $ cp bad-abs "$target_meta"
  $ dune cache trim --trimmed-size 0 2>&1 | head -n 3
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  [1]
