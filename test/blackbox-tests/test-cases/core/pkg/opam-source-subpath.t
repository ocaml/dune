Packages can be built from a directory of their source archive, given by the
x-subpath extension field of opam 2.0 files (opam's url.subpath; dune reads
opam files up to version 2.0). Dune should keep it in the lock file and build
the package from that directory.

  $ mkrepo

A source archive whose package lives in the "sub" directory:

  $ mkdir -p _mono/sub
  $ echo "from the root" > _mono/root.txt
  $ echo "from sub" > _mono/sub/hello.txt
  $ tar czf mono.tar.gz _mono
  $ echo $PWD/mono.tar.gz >> fake-curls
  $ checksum=md5=$(md5sum mono.tar.gz | cut -f1 -d' ')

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
  [1]

The package is built from the "sub" directory of the archive:

  $ build_pkg foo
  File "dune.lock/foo.0.0.1.pkg", line 4, characters 30-33:
  4 |  (all_platforms ((action (run cat hello.txt)))))
                                    ^^^
  Error: Logs for package foo
  cat: hello.txt: No such file or directory
  
  [1]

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
  $ build_pkg local-dir 2>&1 | sed -E 's/characters [0-9]+-[0-9]+:/characters N-N:/; s/\^\^\^+/^...^/'
  File "dune.lock/local-dir.pkg", line 5, characters N-N:
  5 |   (subpath sub)))
         ^...^
  Error: Unknown field "subpath"
  [1]
  $ rm ${default_lock_dir}/local-dir.pkg

A local archive is unpacked straight into the package's source directory, so a
subpath is not supported there:

  $ make_lockpkg local-archive <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/mono.tar.gz)
  >   (subpath sub)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg local-archive 2>&1 | sed -E 's/characters [0-9]+-[0-9]+:/characters N-N:/; s/\^\^\^+/^...^/'
  File "dune.lock/local-archive.pkg", line 5, characters N-N:
  5 |   (subpath sub)))
         ^...^
  Error: Unknown field "subpath"
  [1]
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
  $ build_pkg escape 2>&1 | sed -E 's/characters [0-9]+-[0-9]+:/characters N-N:/; s/\^\^\^+/^...^/'
  File "dune.lock/escape.pkg", line 6, characters N-N:
  6 |   (subpath ../sub)))
         ^...^
  Error: Unknown field "subpath"
  [1]
