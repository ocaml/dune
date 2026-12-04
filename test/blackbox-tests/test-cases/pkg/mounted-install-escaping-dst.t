An install destination beginning with .. in a mounted package. The package
builds as a workspace project, where the destination is only deprecated
(stanzas/install/start-install-dst-with-parent-error.t); warnings are off in
mounts, as for vendored projects.

  $ make_lockdir
  $ make_named_package_project main 3.25 foo
  $ mkdir _source
  $ (cd _source && make_dune_project_with_package 3.10 foo)
  $ cat > _source/dune <<'EOF'
  > (install
  >  (section share)
  >  (files (data as ../escaped)))
  > EOF
  $ echo data > _source/data
  $ make_dune_source_lockpkg native foo "$PWD/_source"

  $ (cd _source && dune build --root . foo.install && grep escaped _build/default/foo.install)
    "_build/install/default/share/escaped" {"../escaped"}

  $ mkdir use
  $ cat > use/dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (deps (package foo))
  >  (action (progn)))
  > EOF
  $ dune build @use/foo
  File "_build/default/.pkg/foo/dune", line 3, characters 17-27:
  Error: The destination path ../escaped begins with .. which is not allowed.
  Destinations in install stanzas may not begin with .. to prevent a package's
  installed files from escaping that package's install directories.
  [1]

Where the file lands in the package layout:

  $ find _build/_private/default/.packages -name escaped | sed 's|/[0-9a-f]*/|/<key>/|'
  find: '_build/_private/default/.packages': No such file or directory
  [1]

From 3.11 the workspace project warns. The mounted package:

  $ sed -i 's/3.10/3.11/' _source/dune-project
  $ (cd _source && dune build --root . foo.install 2>&1 | grep Warning)
  Warning: The destination path ../escaped begins with .. which will become an
  $ dune build @use/foo
  File "_build/default/.pkg/foo/dune", line 3, characters 17-27:
  Error: The destination path ../escaped begins with .. which is not allowed.
  Destinations in install stanzas may not begin with .. to prevent a package's
  installed files from escaping that package's install directories.
  [1]
