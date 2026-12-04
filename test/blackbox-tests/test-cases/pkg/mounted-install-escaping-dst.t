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

The file lands in the section's root of the package layout, as it does in
the workspace install directory.

  $ find _build/_private/default/.packages -name escaped | sed 's|/[0-9a-f]*/|/<key>/|'
  _build/_private/default/.packages/<key>/share/escaped

From 3.11 the workspace project warns; the mounted package stays silent.

  $ sed -i 's/3.10/3.11/' _source/dune-project
  $ (cd _source && dune build --root . foo.install 2>&1 | grep Warning)
  Warning: The destination path ../escaped begins with .. which will become an
  $ dune build @use/foo

A destination climbing above the install prefix is an internal error, as it
is on main for a workspace build. This is a known regression for mounts
(previously a user error), tracked separately.

  $ cat > _source/dune <<'EOF'
  > (install
  >  (section share)
  >  (files (data as ../../../../x)))
  > EOF
  $ dune build @use/foo 2>&1 | grep -E 'Internal error|as_in_source_tree_exn|share/foo'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("[as_in_source_tree_exn] called on something not in source tree",
           "$TESTCASE_ROOT/share/foo/../../../../x"
  [1]
