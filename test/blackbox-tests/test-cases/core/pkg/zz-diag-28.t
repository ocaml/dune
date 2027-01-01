In watch mode, a failed download is tried again when the lock directory changes.

  $ export DUNE_CACHE=disabled
  $ make_lockdir
  $ make_dune_project 3.26
  $ echo contents > file
  $ tar cf test.tar file
  $ make_test_pkg() {
  > make_lockpkg test <<EOF
  > (version $1)
  > (source (fetch (url http://localhost:1)))
  > (build (run cat file))
  > EOF
  > }
  $ make_test_pkg 1

The fake curl serves a file only once, unless it cannot record that it did. The
build can restart during a download, which then has to work again:

  $ touch fake-curls
  $ ln -s /dev/null already-served
  $ target=$(get_build_pkg_dir test)/target
  $ start_dune
  $ build $target
  Failure
  [1]
  $ echo test.tar > fake-curls
  $ make_test_pkg 2
  $ build $target
  Success
  $ stop_dune_quiet

  $ dune trace cat > trace.json
  $ jq -r 'select(.name == "build-restart") | .args.reasons[]' trace.json \
  >   | sort | uniq -c
  $ jq -c 'select(.cat == "file_watcher" and .name != "sync")
  >   | [.name, .args]' trace.json | sort | uniq -c | sort -rn | head -40
