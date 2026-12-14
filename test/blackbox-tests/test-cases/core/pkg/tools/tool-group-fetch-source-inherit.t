A tool in an inheriting group whose source has to be downloaded.

The source of foo is a tarball, served by the fake curl:

  $ mkdir foo
  $ printf '#!/bin/sh\necho tool foo\n' > foo/foo.sh
  $ tar cf foo.tar foo
  $ rm -rf foo
  $ checksum=$(md5sum foo.tar | cut -f1 -d' ')
  $ echo foo.tar >> fake-curls
  $ PORT=1

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" ]
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "cp foo.sh %{bin}%/foo" ]
  >   [ "chmod" "+x" "%{bin}%/foo" ]
  > ]
  > url {
  >  src: "http://0.0.0.0:$PORT"
  >  checksum: [ "md5=$checksum" ]
  > }
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools foo)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1


Building foo downloads the tarball and installs the script it contains:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  $ _build/_private/default/.dev-tool/foo/foo/target/bin/foo
  tool foo
