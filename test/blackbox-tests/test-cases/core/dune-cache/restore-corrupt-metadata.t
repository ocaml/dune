Corrupt shared cache metadata whose files do not match the rule's declared
targets should be treated as a cache miss without crashing or touching sibling
targets.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ export DUNE_CACHE_STORAGE_MODE=copy

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (target foo)
  >  (action (write-file foo hello)))
  > (rule
  >  (target bar)
  >  (action (write-file bar world)))
  > EOF

  $ dune build foo bar
  $ foo_digest=$(find "$DUNE_CACHE_ROOT/db/files/v4" -mindepth 2 -type f -exec grep -lx 'hello' {} + | xargs basename)
  $ bar_digest=$(find "$DUNE_CACHE_ROOT/db/files/v4" -mindepth 2 -type f -exec grep -lx 'world' {} + | xargs basename)
  $ foo_meta=$(find "$DUNE_CACHE_ROOT/db/meta/v5" -mindepth 2 -type f -exec grep -l "3:foo32:$foo_digest" {} +)
  $ chmod u+w "$foo_meta"

Case 1: empty metadata crashes with Code_error instead of treating as cache miss.
  $ printf '((8:metadata)(5:files))' > "$foo_meta"
  $ rm -rf _build
  $ dune build foo 2>&1 | censor
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("No matching directory target",
     { path = In_build_dir "default/foo"
     ; targets =
         { root = In_build_dir "default"
         ; files = set { "foo" }
         ; dirs = set {}
         }
     })
  Raised at Stdune__Code_error.raise in file
    "otherlibs/stdune/src/code_error.ml", line 10, characters 30-62
  Called from Dune_engine__Build_system.build_file_impl.(fun) in file
    "src/dune_engine/build_system.ml", lines 1113-1117, characters 11-14
  Called from Fiber__Scheduler.exec in file "src/fiber/src/scheduler.ml", line
    122, characters 11-14
  -> required by ("build-file", In_build_dir "default/foo")
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]

Case 2: metadata referencing a sibling rule's target and a missing file must not
delete the sibling target when restore unwinds.
  $ printf '((8:metadata)(5:files(3:bar32:%s)(7:missing32:00000000000000000000000000000000)))' "$bar_digest" > "$foo_meta"
  $ rm -rf _build
  $ dune build bar
  $ dune build foo 2>&1 | censor
  Warning: cache store error [$DIGEST1]: ((in_cache
  ((bar $DIGEST2) (missing
  $DIGEST3))) (computed ((foo
  $DIGEST4)))) after executing action at dune:1
  $ test -f _build/default/bar && echo "bar still exists" || echo "bar was deleted!"
  bar was deleted!
