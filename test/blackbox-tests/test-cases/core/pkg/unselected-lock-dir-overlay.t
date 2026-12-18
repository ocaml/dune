An unreadable overlay file in a lock directory that the build context does not
select must not affect building the packages of the selected lock directory.

  $ cat > dune-workspace <<EOF
  > (lang dune 3.20)
  > (lock_dir
  >  (path dune.lock))
  > (lock_dir
  >  (path other.lock))
  > (context
  >  (default
  >   (lock_dir dune.lock)))
  > EOF

The selected lock directory has a package with an overlay file:

  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (build
  >  (system "cat data"))
  > EOF
  $ make_lockpkg_file foo data <<EOF
  > foo data
  > EOF

The unselected lock directory has a package whose overlay file is unreadable:

  $ source_lock_dir=other.lock make_lockdir
  $ source_lock_dir=other.lock make_lockpkg bar <<EOF
  > (version 0.0.1)
  > EOF
  $ source_lock_dir=other.lock make_lockpkg_file bar secret <<EOF
  > secret
  > EOF
  $ chmod 000 other.lock/bar.files/secret

  $ dune build @pkg-install
  foo data

Editing the selected overlay rebuilds the package:

  $ echo "foo data edited" > dune.lock/foo.files/data
  $ dune build @pkg-install
  foo data edited

  $ chmod 644 other.lock/bar.files/secret
