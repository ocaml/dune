Locking an inheriting tool group in a project that pins a package the tool
needs, and that the project itself does not depend on.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg baz <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" "baz" ]
  > EOF

The project pins baz to a local directory, at version 3:

  $ mkdir _baz
  $ cat > _baz/dune-project <<EOF
  > (lang dune 3.20)
  > (package (name baz) (allow_empty))
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (pin
  >  (url "file://$PWD/_baz")
  >  (package
  >   (name baz)
  >   (version 3)))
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


The group gets the pinned baz.3, not the baz.0.0.1 of the repository:

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - baz.3
  - foo.0.0.1

