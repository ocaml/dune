Repro: retargeting a symlink to a directory is missed for cached descendants
in watch mode on macOS because dune_fsevents_kind_of_flags classifies symlinks
as File instead of triggering Queue_overflow.

  $ setup_xdg_runtime_dir

  $ cat > dune-project <<EOF
  > (lang dune 3.23)
  > EOF

  $ mkdir dir1 dir2
  $ echo v1 > dir1/a
  $ echo v2 > dir2/a
  $ ln -s dir1 link

  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (deps link/a)
  >  (action (copy link/a out)))
  > EOF

  $ start_dune
  $ build out
  Success
  $ cat _build/default/out
  v1

Atomically retarget [link] from [dir1] to [dir2] and flush the watcher.
FSEvents emits Queue_overflow for symlink changes so cached descendants under
[link/] are invalidated:

  $ ln -s dir2 link.tmp
  $ mv -f link.tmp link
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ cat _build/default/out
  v2

  $ stop_dune_quiet
