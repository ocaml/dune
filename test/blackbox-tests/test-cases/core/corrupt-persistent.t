  $ make_dune_project 2.0

  $ cat > dune << EOF
  > (rule (target a) (deps) (action (bash "echo a > a")))
  > EOF

  $ dune build a

Delete last 10 chars of the .db file to corrupt it

  $ truncate -s -10 _build/.db

Dune log the corrupted file and recover

  $ dune build a
  $ dune trace cat | jq_dune 'logs("corrupt")'
  {
    "message": "Warning: Failed to load corrupted file",
    "file": "_build/.db",
    "error": "input_value: truncated object"
  }

Truncate right after the magic header (0 bytes of Marshal payload)

  $ magic_len=$(awk -F: '{print length($1) + 1; exit}' _build/.db)
  $ truncate -s "$magic_len" _build/.db
  $ dune build a
  Error: exception End_of_file
  Raised at Stdune__Result.ok_exn in file "otherlibs/stdune/src/result.ml",
    line 24, characters 15-22
  Called from Dune_util__Persistent.Make.load.load_with_trace in file
    "src/dune_util/persistent.ml", line 96, characters 18-37
  Called from Dune_engine__Workspace_cache.cache in file
    "src/dune_engine/workspace_cache.ml", line 282, characters 11-22
  Called from CamlinternalLazy.do_force_block in file "camlinternalLazy.ml",
    line 49, characters 17-27
  Re-raised at CamlinternalLazy.do_force_block in file "camlinternalLazy.ml",
    line 56, characters 4-11
  Called from CamlinternalLazy.force_lazy_block in file "camlinternalLazy.ml"
    (inlined), line 78, characters 27-67
  Called from Dune_engine__Workspace_cache.get in file
    "src/dune_engine/workspace_cache.ml", line 292, characters 17-35
  Called from Dune_engine__Workspace_cache.fs_memo in file
    "src/dune_engine/workspace_cache.ml", line 293, characters 17-25
  Called from Dune_engine__Fs_memo.Cached_digest.cache in file
    "src/dune_engine/fs_memo.ml", line 95, characters 19-45
  Called from CamlinternalLazy.do_force_block in file "camlinternalLazy.ml",
    line 49, characters 17-27
  Re-raised at CamlinternalLazy.do_force_block in file "camlinternalLazy.ml",
    line 56, characters 4-11
  Called from CamlinternalLazy.force_lazy_block in file "camlinternalLazy.ml"
    (inlined), line 78, characters 27-67
  Called from Dune_engine__Fs_memo.Cached_digest.delete_very_recent_entries in
    file "src/dune_engine/fs_memo.ml", line 117, characters 16-32
  Called from Dune_engine__Build_system.run_with_error_collection.f in file
    "src/dune_engine/build_system.ml", line 1400, characters 4-43
  Called from Fiber__Scheduler.exec_fiber_thunk in file
    "src/fiber/src/scheduler.ml", line 430, characters 8-12
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
  $ dune trace cat | jq_dune 'logs("corrupt")'
