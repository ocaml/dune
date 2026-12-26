Retargeting a symlink to a directory in watch mode on macOS.

  $ setup_xdg_runtime_dir

  $ cat > dune-project <<EOF
  > (lang dune 3.23)
  > EOF

  $ mkdir -p dir1/sub dir2/sub
  $ echo a > dir1/sub/f1
  $ echo a > dir2/sub/f1
  $ echo b > dir2/sub/f2
  $ ln -s dir1 link

  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (deps (glob_files link/sub/*))
  >  (action (with-stdout-to out (echo "%{deps}"))))
  > EOF

  $ start_dune
  $ build out
  Success
  $ cat _build/default/out
  link/sub/f1

Retarget [link] from [dir1] to [dir2] and flush the watcher.
BUG: FSEvents reports the symlink as File rather than triggering subtree
invalidation, so cached directory listings under [link/sub/] stay stale:

  $ ln -sfn dir2 link
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ cat _build/default/out
  link/sub/f1

  $ stop_dune_quiet
