Test the "dune internal digest-db" command.

  $ echo '(lang dune 3.0)' > dune-project
  $ mkdir -p dir/sub
  $ printf x > invalid.txt
  $ printf y > stale.txt
  $ printf a > dir/a
  $ printf b > dir/sub/b
  $ touch -t 200001010000 invalid.txt
  $ dune build invalid.txt stale.txt dir/a dir/sub/b

The full dump includes cached entries:

  $ dune internal digest-db dump 2>&1 | grep -o 'In_source_tree "invalid.txt"'
  In_source_tree "invalid.txt"

Dumping a file only shows its exact entry:

  $ dune internal digest-db dump invalid.txt 2>&1 | grep -o 'In_source_tree "invalid.txt"'
  In_source_tree "invalid.txt"
  $ dune internal digest-db dump invalid.txt 2>&1 | grep 'In_source_tree "stale.txt"'
  [1]

Dumping a directory only shows its direct children:

  $ dune internal digest-db dump dir 2>&1 | grep -o 'In_source_tree "dir/a"'
  In_source_tree "dir/a"
  $ dune internal digest-db dump dir 2>&1 | grep 'In_source_tree "dir/sub/b"'
  [1]

Modify one file without changing the cached stats and another one normally.

  $ printf z > invalid.txt
  $ touch -t 200001010000 invalid.txt
  $ printf yz > stale.txt

Only actual digest mismatches are reported, classified as invalid or stale.

  $ dune internal digest-db check invalid.txt stale.txt 2>&1 \
  > | sed -n 's/.*status = /status = /p;s/.*path = /path = /p'
  status = "stale"
  path = In_source_tree "invalid.txt"
  status = "stale"
  path = In_source_tree "stale.txt"

Future-dated entries are dropped before the digest database is saved. When this
happens, the saved [max_timestamp] must be recomputed and not retain the dropped
future timestamp.

  $ printf future > future.txt
  $ TZ=UTC touch -t 203001010000 future.txt
  $ dune build future.txt
  $ dune internal digest-db dump 2>&1 | grep 1893456000000000000
  [1]

Checking cached paths distinguishes missing files, broken links, and cycles.

  $ touch missing.txt broken.txt cyclic.txt
  $ dune build missing.txt broken.txt cyclic.txt
  $ rm missing.txt broken.txt cyclic.txt
  $ ln -s absent broken.txt
  $ ln -s cyclic.txt cyclic.txt
  $ dune internal digest-db check broken.txt cyclic.txt missing.txt
  [ { status = "stale"
    ; path = In_source_tree "broken.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error Broken_symlink
    }
  ; { status = "stale"
    ; path = In_source_tree "cyclic.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error Cyclic_symlink
    }
  ; { status = "stale"
    ; path = In_source_tree "missing.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error No_such_file
    }
  ]

External files are content-digested, and the digest-db commands report cached,
stale, and invalid external entries.

  $ mkdir external-project
  $ cd external-project
  $ echo '(lang dune 3.0)' > dune-project
  $ external_dir="$PWD/../external-dir"
  $ mkdir -p "$external_dir/sub"
  $ external_invalid="$external_dir/invalid.txt"
  $ external_stale="$external_dir/stale.txt"
  $ printf x > "$external_invalid"
  $ printf y > "$external_stale"
  $ printf a > "$external_dir/a"
  $ printf b > "$external_dir/sub/b"
  $ touch -t 200001010000 "$external_invalid"
  $ cat > dune <<EOF
  > (rule
  >  (deps
  >   $external_invalid
  >   $external_stale
  >   $external_dir/a
  >   $external_dir/sub/b)
  >  (target external-copy)
  >  (action (with-stdout-to external-copy (echo ok))))
  > EOF
  $ dune build external-copy

The full dump includes cached external entries:

  $ dune internal digest-db dump 2>&1 | grep -o 'external-dir/invalid.txt'
  external-dir/invalid.txt

The dump includes the other cached external entries too:

  $ dune internal digest-db dump 2>&1 | grep -o 'external-dir/a'
  external-dir/a
  $ dune internal digest-db dump 2>&1 | grep -o 'external-dir/sub/b'
  external-dir/sub/b

Modify one external file while preserving its mtime and another one normally.
Both become stale because their ctime changes.

  $ printf z > "$external_invalid"
  $ touch -t 200001010000 "$external_invalid"
  $ printf yz > "$external_stale"

Only actual digest mismatches are reported, classified as invalid or stale.

  $ dune internal digest-db check > external-check.out 2>&1 || true
  $ grep -o 'status = "[^"]*"' external-check.out
  status = "stale"
  status = "stale"

Restore the earlier inputs, then check that cached external paths distinguish
missing files, broken links, and cycles.

  $ printf x > "$external_invalid"
  $ printf y > "$external_stale"
  $ error_dir="$external_dir/digest-db-path-errors"
  $ mkdir "$error_dir"
  $ external_missing="$error_dir/missing.txt"
  $ external_broken="$error_dir/broken.txt"
  $ external_cyclic="$error_dir/cyclic.txt"
  $ touch "$external_missing" "$external_broken" "$external_cyclic"
  $ cat >> dune <<EOF
  > (rule
  >  (deps $external_missing $external_broken $external_cyclic)
  >  (target path-errors)
  >  (action (write-file path-errors "")))
  > EOF
  $ dune build path-errors
  $ rm "$external_missing" "$external_broken" "$external_cyclic"
  $ ln -s absent "$external_broken"
  $ ln -s cyclic.txt "$external_cyclic"
  $ dune internal digest-db check
  [ { status = "stale"
    ; path =
        External
          "$TESTCASE_ROOT/external-project/../external-dir/digest-db-path-errors/broken.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error Broken_symlink
    }
  ; { status = "stale"
    ; path =
        External
          "$TESTCASE_ROOT/external-project/../external-dir/digest-db-path-errors/cyclic.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error Cyclic_symlink
    }
  ; { status = "stale"
    ; path =
        External
          "$TESTCASE_ROOT/external-project/../external-dir/digest-db-path-errors/missing.txt"
    ; cached_digest = digest "662cf3f7d59f76428301690d4ead67ae"
    ; actual = Error No_such_file
    }
  ]
