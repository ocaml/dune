Test the dev variable in the dependency filters of local packages.

opam sets dev to true for a package built from a source checkout, which is
what a local package is. Its {dev} dependencies are installed by
`opam install . --deps-only`, but not those of its dependencies.

  $ mkrepo

  $ mkpkg foo <<EOF
  > EOF

  $ mkpkg bar <<EOF
  > EOF

  $ mkpkg depends-on-bar-with-dev <<EOF
  > depends: [
  >   "bar" {dev}
  > ]
  > EOF

  $ cat > x.opam <<EOF
  > opam-version: "2.0"
  > depends: [
  >   "foo" {dev}
  >   "depends-on-bar-with-dev"
  > ]
  > EOF

The dev dependency foo of the local package is missing from the solution. The
dev dependency bar of a package from the repository is correctly excluded:

  $ solve_project <<EOF
  > (lang dune 3.26)
  > EOF
  Solution for dune.lock:
  - depends-on-bar-with-dev.0.0.1
