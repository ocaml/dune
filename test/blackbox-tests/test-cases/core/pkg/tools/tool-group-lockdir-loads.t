Count how often Dune loads a tool group's lock directory when resolving
packages. The tool depends on two packages with no dependencies of their own.

  $ mkrepo
  $ mkpkg a </dev/null
  $ mkpkg b </dev/null
  $ echo 'depends: [ "a" "b" ]' | mkpkg demo
  $ make_dune_project 3.26
  $ cat >dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository (name mock) (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group (tools demo) (lock_dir (repositories mock)))
  > EOF
  $ dune tools install demo
  Solution for _build/.dev-tools.locks/demo:
  - a.0.0.1
  - b.0.0.1
  - demo.0.0.1

Rebuild the installed targets to exclude solving and installation from the trace.

  $ count_loads() {
  >   dune build "_build/_private/default/.dev-tool/demo/$1/target" &&
  >     dune trace cat | jq -s '[.[] | select(.name == "load_lock_dir")] | length'
  > }

One load to populate the package database should suffice in both builds.
Currently there is an additional load for each resolved package.

  $ count_loads a
  2
  $ count_loads demo
  4
