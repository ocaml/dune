Packages can be built from a directory of their source archive, given by the
`x-subpath` extension field.

  $ mkrepo

A source archive with packages living in "sub" and "nested/pkg":

  $ mkdir -p _mono/sub _mono/nested/pkg
  $ echo "from the root" > _mono/root.txt
  $ echo "from sub" > _mono/sub/hello.txt
  $ echo "from nested" > _mono/nested/pkg/hello.txt
  $ tar czf mono.tar.gz _mono
  $ echo $PWD/mono.tar.gz >> fake-curls
  $ checksum=sha256=$(sha256sum mono.tar.gz | cut -f1 -d' ')

  $ mkpkg foo <<EOF
  > x-subpath: "sub"
  > build: [ "cat" "hello.txt" ]
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF

  $ mkpkg bar <<EOF
  > x-subpath: "nested/pkg"
  > build: [ "cat" "hello.txt" ]
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF

  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends foo bar))
  > EOF
  Solution for dune.lock:
  - bar.0.0.1
  - foo.0.0.1

The subpaths are recorded in the lock files:

  $ grep subpath ${default_lock_dir}/foo.0.0.1.pkg ${default_lock_dir}/bar.0.0.1.pkg
  dune.lock/foo.0.0.1.pkg:  (subpath sub)))
  dune.lock/bar.0.0.1.pkg:  (subpath nested/pkg)))

Each package is built from its respective subdirectory of the shared archive:

  $ build_pkg foo
  from sub
  $ build_pkg bar
  from nested

The remaining cases use hand-written lock files.

  $ rm -rf ${default_lock_dir}
  $ make_lockdir

A local directory source with a subpath:

  $ make_lockpkg local-dir <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/_mono)
  >   (subpath sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg local-dir
  from sub

As in opam, the subpath is joined to the source directory, so a leading slash
does not make it absolute:

  $ make_lockpkg leading-slash <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/_mono)
  >   (subpath /sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg leading-slash
  from sub

A local archive source with a subpath:

  $ make_lockpkg local-archive <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/mono.tar.gz)
  >   (subpath sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg local-archive
  from sub

A git source with a subpath:

  $ cp -r _mono _git_mono
  $ git -C _git_mono init --quiet
  $ git -C _git_mono add -A
  $ git -C _git_mono commit --quiet -m "initial"
  $ rev=$(git -C _git_mono rev-parse HEAD)
  $ make_lockpkg git-subpath <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url git+file://$PWD/_git_mono#$rev)
  >   (subpath nested/pkg)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg git-subpath
  from nested

A subpath may not point outside of the source:

  $ make_lockpkg escape <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1/mono.tar.gz)
  >   (checksum $checksum)
  >   (subpath ../sub)))
  > EOF
  $ build_pkg escape
  File "dune.lock/escape.pkg", line 6, characters 11-17:
  6 |   (subpath ../sub)))
                 ^^^^^^
  Error: subpath "../sub" points outside of the source
  [1]
  $ rm ${default_lock_dir}/escape.pkg

Modifying a local archive that has a subpath invalidates the build:

  $ mkdir -p _mutable/sub
  $ echo "from mutable v1" > _mutable/sub/hello.txt
  $ tar czf mutable.tar.gz _mutable
  $ make_lockpkg local-archive-stale <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/mutable.tar.gz)
  >   (subpath sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg local-archive-stale
  from mutable v1
  $ echo "from mutable v2" > _mutable/sub/hello.txt
  $ tar czf mutable.tar.gz _mutable
  $ build_pkg local-archive-stale
  from mutable v2
  $ cat _build/_private/default/.pkg/local-archive-stale/source/hello.txt
  from mutable v2

A local archive given by a relative path can have a subpath:

  $ make_lockpkg relative-archive <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://mutable.tar.gz)
  >   (subpath sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg relative-archive
  from mutable v2

A missing subpath in a fetched archive is reported. The error points at
`(url ...)` since the subpath has no location of its own:

  $ make_lockpkg missing-subpath <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1/mono.tar.gz)
  >   (checksum $checksum)
  >   (subpath does-not-exist)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg missing-subpath
  File "dune.lock/missing-subpath.pkg", line 4, characters 7-35:
  4 |   (url http://0.0.0.0:1/mono.tar.gz)
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: subpath "does-not-exist" does not exist in the source
  [1]

A subpath pointing to a regular file in a fetched archive is reported:

  $ make_lockpkg file-subpath <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1/mono.tar.gz)
  >   (checksum $checksum)
  >   (subpath root.txt)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg file-subpath
  File "dune.lock/file-subpath.pkg", line 4, characters 7-35:
  4 |   (url http://0.0.0.0:1/mono.tar.gz)
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: subpath "root.txt" is not a directory in the source
  [1]

`subpath` is rejected on `extra_sources`:

  $ echo "extra" > extra.txt
  $ make_lockpkg extra-source-subpath <<EOF
  > (version 0.0.1)
  > (extra_sources
  >  (extra.txt
  >   (fetch
  >    (url file://$PWD/extra.txt)
  >    (subpath sub))))
  > (build (run cat extra.txt))
  > EOF
  $ build_pkg extra-source-subpath 2>&1 | grep Error
  Error: extra sources do not support a subpath
  [1]
  $ rm ${default_lock_dir}/extra-source-subpath.pkg

Root and empty `x-subpath` values (`"."` and `""`) are omitted from lock
files:

  $ rm -rf ${default_lock_dir}
  $ mkpkg dot-subpath <<EOF
  > x-subpath: "."
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF
  $ mkpkg empty-subpath <<EOF
  > x-subpath: ""
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF
  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends dot-subpath empty-subpath))
  > EOF
  Solution for dune.lock:
  - dot-subpath.0.0.1
  - empty-subpath.0.0.1
  $ grep subpath ${default_lock_dir}/dot-subpath.0.0.1.pkg ${default_lock_dir}/empty-subpath.0.0.1.pkg
  [1]

An escaping `x-subpath` is rejected when locking:

  $ rm -rf ${default_lock_dir}
  $ mkpkg bad-subpath <<EOF
  > x-subpath: "../sub"
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF
  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends bad-subpath))
  > EOF
  File "$TESTCASE_ROOT/mock-opam-repository/packages/bad-subpath/bad-subpath.0.0.1/opam", line 1, characters 0-0:
  Error: subpath "../sub" points outside of the source
  [1]

Duplicate x-subpath fields should keep the first value rather than silently
overwriting it:

  $ rm -rf ${default_lock_dir}
  $ mkpkg dup-subpath <<EOF
  > x-subpath: "sub"
  > x-subpath: "nested/pkg"
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF
  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends dup-subpath))
  > EOF
  Solution for dune.lock:
  - dup-subpath.0.0.1
  $ grep subpath ${default_lock_dir}/dup-subpath.0.0.1.pkg
    (subpath sub)))

In opam-version "2.0.1", x-subpath should be handled just like in 2.0, and
url.subpath should be accepted on 2.0 files:

  $ rm -rf ${default_lock_dir}
  $ mkdir -p mock-opam-repository/packages/subpath-201/subpath-201.0.0.1
  $ cat > mock-opam-repository/packages/subpath-201/subpath-201.0.0.1/opam <<EOF
  > opam-version: "2.0.1"
  > x-subpath: "sub"
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  > }
  > EOF
  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends subpath-201))
  > EOF
  Solution for dune.lock:
  - subpath-201.0.0.1
  $ grep subpath ${default_lock_dir}/subpath-201.0.0.1.pkg
  [1]

  $ rm -rf ${default_lock_dir}
  $ mkdir -p mock-opam-repository/packages/url-subpath-20/url-subpath-20.0.0.1
  $ cat > mock-opam-repository/packages/url-subpath-20/url-subpath-20.0.0.1/opam <<EOF
  > opam-version: "2.0"
  > url {
  >   src: "http://0.0.0.0:1/mono.tar.gz"
  >   checksum: "$checksum"
  >   subpath: "sub"
  > }
  > EOF
  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends url-subpath-20))
  > EOF
  File "$TESTCASE_ROOT/mock-opam-repository/packages/url-subpath-20/url-subpath-20.0.0.1/opam", line 1, characters 0-0:
  Error: unable to parse opam file
  The url.subpath field is not allowed in files with `opam-version` <= 2.0
  [1]
