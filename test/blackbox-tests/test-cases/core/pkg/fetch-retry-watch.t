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

The file recording the downloads exists from the start, so that a download does
not add a file to the project and restart the build:

  $ touch fake-curls already-served
  $ target=$(get_build_pkg_dir test)/_install
  $ start_dune
  $ build $target
  Failure
  [1]
  $ echo test.tar > fake-curls
  $ make_test_pkg 2
  $ build $target
  Success
  $ stop_dune_quiet
