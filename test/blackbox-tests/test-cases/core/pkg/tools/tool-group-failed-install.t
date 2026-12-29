Failing to install a tool does not prevent building the project.

  $ mkrepo
  $ mkpkg unbuildable <<EOF
  > build: [ "false" ]
  > EOF

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (lock_dir (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools unbuildable)
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools unsolvable)
  >  (lock_dir (repositories mock)))
  > EOF
  $ build_project() {
  >   echo "(rule (with-stdout-to x (echo \"$1\")))" > dune
  >   dune build && cat _build/default/x
  > }

A tool that fails to build:

  $ dune tools install unbuildable > /dev/null 2>&1
  [1]
  $ build_project "built after a build failure"
  built after a build failure

A tool that cannot be solved:

  $ dune tools install unsolvable > /dev/null 2>&1
  [1]
  $ build_project "built after a solver failure"
  built after a solver failure
