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
  Error: failed to extract '0'
  Reason: 'tar' failed with non-zero exit code '1' and output:
  - tar: not a tar archive
  [1]
