Lock packages whose opam files use old names of `src`.

  $ mkrepo
  $ make_dune_project 3.25
  $ cat >> dune-project <<EOF
  > (package (name x) (allow_empty) (depends foo))
  > EOF
  $ add_mock_repo_if_needed

The source is in the lock file:

  $ mkpkg foo 1 <<EOF
  > url {
  >   archive: "https://example.com/foo.tar.gz"
  >   checksum: "md5=d41d8cd98f00b204e9800998ecf8427e"
  > }
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1
  $ cat dune.lock/foo.1.pkg
  (version 1)
  
  (source
   (fetch
    (url https://example.com/foo.tar.gz)
    (checksum md5=d41d8cd98f00b204e9800998ecf8427e)))

Another old name:

  $ mkpkg foo 1 <<EOF
  > url {
  >   http: "https://example.com/foo.tar.gz"
  >   checksum: "md5=d41d8cd98f00b204e9800998ecf8427e"
  > }
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1
  $ cat dune.lock/foo.1.pkg
  (version 1)
  
  (source
   (fetch
    (url https://example.com/foo.tar.gz)
    (checksum md5=d41d8cd98f00b204e9800998ecf8427e)))
