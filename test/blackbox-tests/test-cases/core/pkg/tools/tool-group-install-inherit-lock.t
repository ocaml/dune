Installing a tool group that was already locked with dune tools lock.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" ]
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/foo" ]
  >   [ "sh" "-c" "echo 'echo hello from foo' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/foo" ]
  > ]
  > EOF

The project depends on bar, and so does the tool foo:

  $ make_named_package_project x 3.26 "bar"
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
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

The group takes bar from the project and only locks foo:

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1
  $ ls _build/.dev-tools.locks/foo
  foo.0.0.1.pkg
  lock.dune

Installing the group locks it again, the same way:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.0.0.1
  $ ls _build/.dev-tools.locks/foo
  foo.pkg
  lock.dune
