Packages can be built from a directory of their source archive, given by the
`x-subpath` extension field.

  $ mkrepo

A source archive whose package lives in the "sub" directory:

  $ mkdir -p _mono/sub
  $ echo "from the root" > _mono/root.txt
  $ echo "from sub" > _mono/sub/hello.txt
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

  $ solve_project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (depends foo))
  > EOF
  Solution for dune.lock:
  - foo.0.0.1

The subpath is recorded in the lock file:

  $ grep subpath ${default_lock_dir}/foo.0.0.1.pkg
    (subpath sub)))

The package is built from the "sub" directory of the archive:

  $ build_pkg foo
  from sub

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
  $ rm ${default_lock_dir}/local-dir.pkg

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
  $ rm ${default_lock_dir}/leading-slash.pkg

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
  $ rm ${default_lock_dir}/local-archive.pkg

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
