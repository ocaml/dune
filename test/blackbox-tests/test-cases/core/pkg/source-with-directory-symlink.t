Test that dune handles sources containing directory symlinks.

Currently, directory symlinks in sources cause failures. This is substantially
improved by resolving the symlinks during extraction.
The non-tarball scenario (happening in case of local pins) isn't fixed however.

--------------------------------------------------------------------------------

Case 1: Local directory source containing a directory symlink.

  $ mkdir _src_local
  $ mkdir _src_local/real_dir
  $ echo "content" > _src_local/real_dir/file.txt
  $ ln -s real_dir _src_local/link_to_dir

  $ make_lockdir

  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/_src_local)))
  > (build (run cat real_dir/file.txt))
  > EOF

CR-someday alizter: This fails because directory symlinks are not supported.
We could potentially resolve them during the copy.

  $ build_pkg foo 2>&1 | sed -E 's/characters 7-[0-9]+:/characters 7-N:/; s/\^\^\^+/^...^/'
  File "$TESTCASE_ROOT/_src_local/link_to_dir", line 1, characters 0-0:
  Error: File unavailable:
  $TESTCASE_ROOT/_src_local/link_to_dir
  Unexpected file kind "S_DIR" (directory)
  -> required by _build/default/.pkg/foo/_install
  [1]

--------------------------------------------------------------------------------

Case 2: Tarball source containing a directory symlink.

  $ mkdir _src_tar
  $ mkdir _src_tar/real_dir
  $ echo "content" > _src_tar/real_dir/file.txt
  $ ln -s real_dir _src_tar/link_to_dir
  $ tar czf _src.tar.gz _src_tar

  $ make_lockpkg bar <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/_src.tar.gz)))
  > (build (run cat link_to_dir/file.txt))
  > EOF

This is now fixed
  $ build_pkg bar
  content

The built source tree contains both entries and the real directory's contents:

  $ ls -d \
  >   _build/default/.pkg/bar/link_to_dir \
  >   _build/default/.pkg/bar/real_dir
  _build/default/.pkg/bar/link_to_dir
  _build/default/.pkg/bar/real_dir
  $ cat _build/default/.pkg/bar/real_dir/file.txt
  content


--------------------------------------------------------------------------------

Case 3: Downloaded tarball containing a directory symlink (with checksum).

  $ make_lockpkg baz <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1)
  >   (checksum md5=$(md5sum $PWD/_src.tar.gz | cut -f1 -d' '))))
  > (build (run cat real_dir/file.txt))
  > EOF

  $ echo $PWD/_src.tar.gz >> fake-curls

This is now fixed
  $ build_pkg baz
  content

--------------------------------------------------------------------------------

Case 4: Git pinned sources

  $ mkdir -p _src_git/real_dir
  $ cd _src_git/
  $ echo "content" > real_dir/file.txt
  $ ln -s real_dir link_to_dir

  $ git init --quiet
  $ echo 'opam-version: "2.0"' > qux.opam
  $ git add -A
  $ git commit --quiet -m "Initial commit"

  $ cd ..

  $ make_lockpkg qux << EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url git+file://$PWD/_src_git)))
  > (build (run cat link_to_dir/file.txt))
  > EOF

This is also fixed
  $ build_pkg qux
  content

