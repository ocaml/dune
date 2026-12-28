Pinning a package to a .zip HTTP archive should extract it with the zip driver,
not tar.

  $ add_mock_repo_if_needed
  $ make_dune_project 3.13
  $ mkrepo

Set up fake tar (GNU tar that fails on zip files) and fake unzip (extracts a
bar.opam file):

  $ mkdir -p .fakebin
  $ cat > .fakebin/tar << 'EOF'
  > #!/usr/bin/env sh
  > case "$1" in
  >   --version)
  >     echo "GNU tar"
  >     ;;
  >   *)
  >     >&2 echo "tar: not a tar archive"
  >     exit 1
  >     ;;
  > esac
  > EOF
  $ chmod +x .fakebin/tar

  $ cat > .fakebin/unzip << 'EOF'
  > #!/usr/bin/env sh
  > # unzip archive -d target
  > cat > "$3/bar.opam" << 'OPAM'
  > opam-version: "2.0"
  > OPAM
  > EOF
  $ chmod +x .fakebin/unzip

Create a dummy .zip archive served by fake-curls:

  $ echo "fake zip payload" > archive.zip
  $ echo archive.zip > fake-curls

  $ cat > foo.opam << 'EOF'
  > opam-version: "2.0"
  > depends: [ "bar" ]
  > pin-depends: [ "bar.1.0.0" "http://0.0.0.0:1/archive.zip" ]
  > EOF

  $ (PATH="$PWD/.fakebin:$PATH" dune_pkg_lock_normalized)
  Solution for dune.lock:
  - bar.1.0.0

A #fragment on a .zip URL should still select the zip driver (both HTTP and
local file://):

  $ rm -rf ${default_lock_dir} dune-workspace foo.opam
  $ make_dune_project 3.26
  $ make_lockdir
  $ echo archive.zip >> fake-curls
  $ make_lockpkg http-zip << EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:2/archive.zip#frag)))
  > (build (run cat bar.opam))
  > EOF
  $ (PATH="$PWD/.fakebin:$PATH" build_pkg http-zip) 2>&1 | grep -E 'Error:|Reason:|- tar:|opam-version:'
  Error: failed to extract 'download'
  Reason: 'tar' failed with non-zero exit code '1' and output:
  - tar: not a tar archive
  [1]

  $ make_lockpkg local-zip << EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/archive.zip#frag)))
  > (build (run cat bar.opam))
  > EOF
  $ (PATH="$PWD/.fakebin:$PATH" build_pkg local-zip) 2>&1 | grep -E 'Error:|Reason:|- tar:|opam-version:'
  Error: failed to extract 'archive.zip'
  Reason: 'tar' failed with non-zero exit code '1' and output:
  - tar: not a tar archive
  [1]
