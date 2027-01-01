This checks what happens when a file available in the cache is used in a directory target.

  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE=enabled

  $ make_directory_targets_project 3.11

  $ cat > dune << EOF
  > (rule
  >  (with-stdout-to file_out (run ./gen.sh)))
  > 
  > (rule
  >  (target (dir dir_out))
  >  (deps gen.sh)
  >  (action
  >   (no-infer
  >    (progn
  >     (run mkdir dir_out)
  >     (with-stdout-to dir_out/a (run ./gen.sh))
  >     (write-file dir_out/b contents_b)))))
  > EOF

  $ cat > gen.sh << EOF
  > #!/usr/bin/env bash
  > >&2 echo running command
  > echo contents
  > EOF
  $ chmod +x gen.sh

We will check whether an entry is linked from the cache. This corresponds to a
file with more than one link.

We prime the cache with the file:

  $ dune build file_out
  running command
  $ is_linked _build/default/file_out
  linked

Then use it in the directory target. We expect the command to run (because we
can not know in advance that it is going to generate that file); but to link
the resulting file from the cache.

  $ dune build dir_out/
  running command
  $ is_linked _build/default/dir_out/a
  linked

Changing a target's declaration from a directory to a file must not reuse the
cached directory, even when the action is unchanged.

  $ export DUNE_TRACE=cache
  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir foo))
  >  (action (bash "mkdir foo; echo contents > foo/bar")))
  > EOF
  $ dune build foo

  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (action (bash "mkdir foo; echo contents > foo/bar")))
  > EOF
  $ dune build foo
  File "dune", lines 1-3, characters 0-74:
  1 | (rule
  2 |  (target foo)
  3 |  (action (bash "mkdir foo; echo contents > foo/bar")))
  Error: Error trying to read targets after a rule was run:
  - foo: Directory produced for a file target. Use (dir foo).
  [1]
  $ dune trace cat | jq_dune -s '[cacheHitsMatching("/foo$")] | length'
  0

An unsandboxed `(diff? ...)` action must not consume another rule's declared
target.

  $ export DUNE_CACHE=disabled
  $ cat > dune <<'EOF'
  > (rule
  >  (targets stamp (dir tree))
  >  (action (bash "mkdir tree; echo child > tree/child; echo ready > stamp")))
  > EOF
  $ dune build stamp tree
  $ cat _build/default/stamp
  ready
  $ echo ready > expected
  $ cat >> dune <<'EOF'
  > (rule
  >  (alias check)
  >  (deps stamp (sandbox none))
  >  (action (diff? expected stamp)))
  > EOF
  $ dune build @check
  File "dune", lines 4-7, characters 0-83:
  4 | (rule
  5 |  (alias check)
  6 |  (deps stamp (sandbox none))
  7 |  (action (diff? expected stamp)))
  Error: Optional diff action cannot consume _build/default/stamp in an
  unsandboxed rule because it is a build target.
  Hint: Use (diff ...) instead of (diff? ...), or enable sandboxing.
  [1]
  $ test -f _build/default/stamp
  $ test -f _build/default/tree/child

The target remains intact for subsequent builds:

  $ dune build stamp tree
  $ cat _build/default/stamp
  ready

Replacing a directory target (including read-only subdirectories) with a file
target and back works incrementally across rule changes.

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir replaced_dir))
  >  (action
  >   (bash
  >    "\| echo running-dir
  >    "\| mkdir -p replaced_dir/ro
  >    "\| echo nested > replaced_dir/ro/file
  >    "\| chmod 555 replaced_dir/ro
  >   )))
  > EOF
  $ dune build replaced_dir
  running-dir
  $ cat _build/default/replaced_dir/ro/file
  nested

  $ cat > dune <<'EOF'
  > (rule
  >  (target replaced_dir)
  >  (action
  >   (bash
  >    "\| echo running-file
  >    "\| echo now-a-file > replaced_dir
  >   )))
  > EOF
  $ dune build replaced_dir
  running-file
  $ cat _build/default/replaced_dir
  now-a-file
  $ dune build replaced_dir

  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir replaced_dir))
  >  (action
  >   (bash
  >    "\| echo running-dir
  >    "\| mkdir -p replaced_dir/ro
  >    "\| echo nested > replaced_dir/ro/file
  >    "\| chmod 555 replaced_dir/ro
  >   )))
  > EOF
  $ dune build replaced_dir
  running-dir
  $ cat _build/default/replaced_dir/ro/file
  nested
  $ dune build replaced_dir

Replacing a former source subdirectory (containing both a built target and a
copied source file) with a file target removes the old build directory via
`remove_target_file`; restoring the subdirectory must re-run its rules and
re-copy its source files.

  $ rm -f dune
  $ mkdir sub
  $ echo hello > sub/a.txt
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (target gen)
  >  (action
  >   (bash
  >    "\| echo running-gen
  >    "\| echo gen > gen
  >   )))
  > (rule
  >  (target copy)
  >  (deps a.txt)
  >  (action (copy a.txt copy)))
  > EOF
  $ dune build sub/gen sub/copy --wait-for-filesystem-clock
  running-gen
  $ cat _build/default/sub/copy
  hello

  $ mv sub sub.bak
  $ cat > dune <<'EOF'
  > (rule
  >  (target sub)
  >  (action (write-file sub file-now)))
  > EOF
  $ dune build sub
  $ cat _build/default/sub
  file-now

  $ cat > dune <<'EOF'
  > (rule
  >  (target other)
  >  (action (write-file other ok)))
  > EOF
  $ mv sub.bak sub
  $ dune build other
  $ dune build sub/gen sub/copy
  running-gen
  $ cat _build/default/sub/copy
  hello
  $ dune build sub/gen sub/copy
