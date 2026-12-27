The watch server must not keep a stale listing of a package sourced from a local
directory. The fs watcher skips editor temporary files, so they are left out of
the package source too. Otherwise the watch server would not notice when one is
deleted.

  $ mkdir -p dep/lib
  $ echo "let x = 1" > dep/lib/a.ml

  $ mkdir project
  $ cd project
  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url
  >    file://$PWD/../dep)))
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends foo))
  > EOF

  $ target="$(get_build_pkg_dir foo)/target"

  $ start_dune

  $ build "$target"
  Success
  $ wait_for_watch_build_summary 1

Emacs creates an autosave file, and a change to the directory makes dune
re-read its listing while the autosave file exists. The autosave file is not
copied:

  $ touch "../dep/lib/#a.ml#"
  $ touch ../dep/lib/b.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$target"
  Success
  $ wait_for_watch_build_summary 2
  $ ls -a $(dirname "$target")/source/lib
  .
  ..
  a.ml
  b.ml

Emacs deletes the autosave file on save.

A change elsewhere in the package makes dune regenerate the package rules,
reusing the listing of lib:

  $ rm "../dep/lib/#a.ml#"
  $ touch ../dep/c.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$target"
  Success
  $ wait_for_watch_build_summary 3

BUG: A directory whose name matches a file-only watcher exclusion (such as
"dir~", "#dir#", or "4913") is not skipped by `is_excluded_dir_name`, yet the
file watcher drops its deletion event, leaving a stale parent directory listing:

  $ mkdir "../dep/lib/dir~"
  $ touch "../dep/lib/dir~/x.ml"
  $ touch ../dep/lib/d.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$target"
  Success
  $ wait_for_watch_build_summary 4

  $ rm -rf "../dep/lib/dir~"
  $ touch ../dep/e.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$target"
  Failure
  [1]
  $ wait_for_watch_build_summary 5

  $ stop_dune
  Success, waiting for filesystem changes...
  Success, waiting for filesystem changes...
  Success, waiting for filesystem changes...
  Success, waiting for filesystem changes...
  File "dune.lock/foo.pkg", line 5, characters 3-182:
  5 |    file://$TESTCASE_ROOT/project/../dep)))
         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Unable to read
  $TESTCASE_ROOT/project/../dep/lib/dir~
  stat($TESTCASE_ROOT/project/../dep/lib/dir~): No such file or directory
  Had 1 error, waiting for filesystem changes...
