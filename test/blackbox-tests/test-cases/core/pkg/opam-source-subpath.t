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

A subpath may not point outside of the source.

BUG: The error leaks a synthetic `./` prefix (`./../sub`) and reports "path
outside the workspace" rather than a subpath-specific error quoting `../sub`:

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
  $ rm ${default_lock_dir}/escape.pkg

BUG: Modifying a local archive that has a subpath does not invalidate the
build, because `Source.kind` routes it through `_fetch` without declaring a
dependency on the local archive file. Expected: rebuilding should pick up the
updated archive and `source/hello.txt` should contain "from mutable v2":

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
  $ cat _build/_private/default/.pkg/local-archive-stale/source/hello.txt
  from mutable v1

BUG: A missing subpath in a fetched archive fails with a raw internal
`opendir(_build/_fetch/...)` error attributed to `(url ...)`. Expected: a
clear user error pointing at `(subpath does-not-exist)`:

  $ make_lockpkg missing-subpath <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1/mono.tar.gz)
  >   (checksum $checksum)
  >   (subpath does-not-exist)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg missing-subpath 2>&1 | dune_cmd subst 'checksum-sha256=[0-9a-f]+-dir' 'checksum-HASH-dir'
  File "dune.lock/missing-subpath.pkg", line 4, characters 7-35:
  4 |   (url http://0.0.0.0:1/mono.tar.gz)
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error:
  opendir(_build/_fetch/checksum-HASH-dir/does-not-exist/): No such file or directory
  [1]

BUG: A subpath pointing to a regular file in a fetched archive fails with a
raw internal `opendir(_build/_fetch/...)` error attributed to `(url ...)`.
Expected: a clear user error pointing at `(subpath root.txt)`:

  $ make_lockpkg file-subpath <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url http://0.0.0.0:1/mono.tar.gz)
  >   (checksum $checksum)
  >   (subpath root.txt)))
  > (build (run cat hello.txt))
  > EOF
  $ build_pkg file-subpath 2>&1 | dune_cmd subst 'checksum-sha256=[0-9a-f]+-dir' 'checksum-HASH-dir'
  File "dune.lock/file-subpath.pkg", line 4, characters 7-35:
  4 |   (url http://0.0.0.0:1/mono.tar.gz)
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error:
  opendir(_build/_fetch/checksum-HASH-dir/root.txt/): Not a directory
  [1]

BUG: A local `file://` entry in `extra_sources` with a `subpath` crashes Dune
with an internal `Code_error` because `Source.kind` routes it to
`Fetch_rules.fetch File`. Expected: `subpath` should be rejected with a user
error on `extra_sources` (or not affect `Source.kind`):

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
  $ build_pkg extra-source-subpath 2>&1 | sed -n '/Internal error/,/Raised/p'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("fetch_local: unpack is not set",
     { url =
         "file://$TESTCASE_ROOT/extra.txt"
     })
  Raised at Stdune__Code_error.raise in file
  [1]
  $ rm ${default_lock_dir}/extra-source-subpath.pkg

BUG: Root and empty `x-subpath` values (`"."` and `""`) are recorded as
`(subpath .)` in lock files instead of being omitted:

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
  dune.lock/dot-subpath.0.0.1.pkg:  (subpath .)))
  dune.lock/empty-subpath.0.0.1.pkg:  (subpath .)))

BUG: An escaping `x-subpath` during `dune pkg lock` fails with a misleading
"path outside the workspace" error and leaks a synthetic `./` prefix.
Expected: a subpath-specific user error quoting `../sub`:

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
  Error: path outside the workspace: ./../sub from .
  [1]
