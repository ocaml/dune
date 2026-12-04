Requesting to build a single package should not build unrelated things:

  $ make_lockdir

  $ make_dune_project 3.25

  $ cat > dune-workspace <<EOF
  > (lang dune 3.20)
  > (pkg enabled)
  > EOF

  $ pkg() {
  > make_lockpkg $1 <<EOF
  > (build (run echo building $1))
  > (version dev)
  > EOF
  > }

These two packages are independent:

  $ pkg foo
  $ pkg bar

We should only see the result of building "foo"

  $ build_pkg foo
  building foo

We should only see the result of building "bar"

  $ build_pkg bar
  building bar

Loading package rules must not resolve or expand unrelated packages, reject
missing sources, or build dependencies needed by their exported environment.

  $ make_lockpkg not-needed <<EOF
  > (version dev)
  > (build (run false))
  > EOF
  $ make_lockpkg unused <<EOF
  > (version dev)
  > (depends not-needed)
  > (source (copy "$PWD/missing-source"))
  > (exported_env (= UNUSED %{pkg:not-needed:version}))
  > (build (run missing-program))
  > EOF
  $ build_pkg bar
  $ test ! -e "$(get_build_pkg_dir not-needed)/_install"

Editing a lock input must rebuild the affected package.

  $ make_lockpkg foo <<EOF
  > (build (run echo rebuilt foo))
  > (version dev)
  > EOF
  $ build_pkg foo
  rebuilt foo

Lock inputs are read as configuration during rule generation. Their contents
are captured in actions without content-digesting source files.

  $ lock_copy=_build/_private/default/.lock/dune.lock
  $ cmp dune.lock/foo.pkg "$lock_copy/foo.pkg"
  $ dune internal digest-db dump 2>&1 | grep 'In_source_tree'
  [1]

Lock inputs preserve binary contents and executable bits, including changes
that leave the bytes unchanged. Removed inputs must not survive in the copy.

  $ mkdir -p dune.lock/foo.files/sub
  $ printf 'payload\000tail\n' > dune.lock/foo.files/sub/data
  $ printf '#!/bin/sh\nexit 0\n' > dune.lock/foo.files/script
  $ chmod +x dune.lock/foo.files/script
  $ dune build "$lock_copy"
  $ cmp dune.lock/foo.files/sub/data "$lock_copy/foo.files/sub/data"
  $ cmp dune.lock/foo.files/script "$lock_copy/foo.files/script"
  $ test -x "$lock_copy/foo.files/script"
  $ chmod -x dune.lock/foo.files/script
  $ dune build "$lock_copy"
  $ test ! -x "$lock_copy/foo.files/script"
  $ rm dune.lock/foo.files/sub/data
  $ dune build "$lock_copy"
  $ test ! -e "$lock_copy/foo.files/sub/data"

  $ dune rules --format=json "$lock_copy" > .#lock-rules
  $ jq -e 'any(.[].action | .. | arrays; .[0] == "write-file")' .#lock-rules
  true
  $ jq -e 'any(.[].action | .. | arrays; .[0] == "copy")' .#lock-rules
  false
  [1]

Binary lock payloads reach the installed package byte-for-byte.

  $ mkdir -p dune.lock/payload.files/sub
  $ printf 'binary\000contents\n' > dune.lock/payload.files/sub/data
  $ cat > dune.lock/payload.files/tool <<'EOF'
  > #!/bin/sh
  > echo payload-ok
  > EOF
  $ chmod +x dune.lock/payload.files/tool
  $ make_lockpkg payload <<'EOF'
  > (version dev)
  > (build (run ./tool))
  > (install (run cp sub/data %{pkg-self:share}/data))
  > EOF
  $ build_pkg payload
  payload-ok
  $ payload_dir=$(get_build_pkg_dir payload)
  $ cmp dune.lock/payload.files/sub/data "$payload_dir/_install/share/payload/data"
  $ build_pkg payload

Changing bytes after the NUL must invalidate the package without changing
its metadata or the payload size.

  $ printf 'binary\000modified\n' > dune.lock/payload.files/sub/data
  $ build_pkg payload
  payload-ok
  $ payload_dir=$(get_build_pkg_dir payload)
  $ cmp dune.lock/payload.files/sub/data "$payload_dir/_install/share/payload/data"

A missing source is reported before anything else of the package: its source
decides how the package is built, so it is needed first. The dependency is not
built.

  $ make_lockpkg source-error-dep <<EOF
  > (version dev)
  > (build (run echo dependency-built))
  > EOF
  $ make_lockpkg source-error <<EOF
  > (version dev)
  > (depends source-error-dep)
  > (source (copy "$PWD/missing-source"))
  > (build (run echo %{pkg:source-error-dep:version}))
  > EOF
  $ build_pkg source-error > source-error.log 2>&1
  [1]
  $ grep -q 'does not exist' source-error.log
  $ if test -d "$(get_build_pkg_dir source-error-dep)/_install"; then
  >   echo dependency-built-before-source-error
  > else
  >   echo source-rejected-first
  > fi
  source-rejected-first

Rule collection for directory-target discovery does not traverse unrelated
package sources: the looping symlink in the external source is never seen, and
the usual diagnostic is reported. Neither package is built.

  $ mkdir query-project query-source
  $ ln -s loop query-source/loop
  $ cd query-project
  $ make_dune_project 3.25
  $ make_lockdir
  $ cat > dune-workspace <<EOF
  > (lang dune 3.20)
  > (pkg enabled)
  > EOF
  $ make_lockpkg requested <<EOF
  > (version dev)
  > (build (run false))
  > EOF
  $ make_lockpkg unrelated <<EOF
  > (version dev)
  > (source (copy "$PWD/../query-source"))
  > EOF
  $ target="$(get_build_pkg_dir requested)/_install"
  $ dune describe targets --context default "$target" 2>&1 | censor
  Error: Directory _build/default/.pkg/requested/_install is a directory
  target. This command does not support the inspection of directory targets.
  [1]
  $ test ! -d "$target"
