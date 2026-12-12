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
  Error: path outside the workspace: ./../sub from .
  [1]
