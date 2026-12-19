Test ocaml/dune#12924:

Outer DUNE_WORKSPACE is cleared in package builds running nested dune, and a
dune-workspace file inside a dependency package's source tree is ignored by
nested dune invocations.

  $ make_lockdir

  $ cat > dune-workspace.custom <<'EOF'
  > (lang dune 3.26)
  > (env
  >  (_
  >   (env-vars
  >    (FROM_OUTER_WORKSPACE yes))))
  > EOF

Create a package source tree that builds with dune and records whether outer
or package-local workspace settings leaked into its build.

  $ mkdir foo-src
  $ cat > foo-src/dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name foo))
  > EOF
  $ cat > foo-src/dune <<'EOF'
  > (rule
  >  (target info)
  >  (action
  >   (with-stdout-to %{target}
  >    (system
  >     "\> echo "DUNE_WORKSPACE=${DUNE_WORKSPACE:-unset}"
  >     "\> echo "FROM_OUTER_WORKSPACE=${FROM_OUTER_WORKSPACE:-unset}"
  >     "\> echo "FROM_PKG_WORKSPACE=${FROM_PKG_WORKSPACE:-unset}"
  >    ))))
  > (install
  >  (package foo)
  >  (section share)
  >  (files info))
  > EOF

Package built via (run dune build -p foo):

  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/foo-src))
  > (build (run dune build -p foo))
  > EOF

A relative DUNE_WORKSPACE does not leak into the sandbox:

  $ DUNE_WORKSPACE=dune-workspace.custom build_pkg foo 2>&1 | censor
  

An absolute DUNE_WORKSPACE does not leak the outer workspace configuration into
the nested dune build:

  $ DUNE_WORKSPACE="$PWD/dune-workspace.custom" build_pkg foo
  $ cat _build/_private/default/.pkg/foo/target/share/foo/info
  DUNE_WORKSPACE=unset
  FROM_OUTER_WORKSPACE=unset
  FROM_PKG_WORKSPACE=unset

Same with (dune) build command:

  $ make_lockpkg foo <<EOF
  > (version 0.0.2)
  > (source (copy $PWD/foo-src))
  > (dune)
  > EOF

  $ DUNE_WORKSPACE=dune-workspace.custom build_pkg foo 2>&1 | censor
  

  $ DUNE_WORKSPACE="$PWD/dune-workspace.custom" build_pkg foo
  $ cat _build/_private/default/.pkg/foo/target/share/foo/info
  DUNE_WORKSPACE=unset
  FROM_OUTER_WORKSPACE=unset
  FROM_PKG_WORKSPACE=unset

A dune-workspace file inside the package's own source tree is ignored by
nested dune builds:

  $ cat > foo-src/dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (env
  >  (_
  >   (env-vars
  >    (FROM_PKG_WORKSPACE yes))))
  > EOF

  $ make_lockpkg foo <<EOF
  > (version 0.0.3)
  > (source (copy $PWD/foo-src))
  > (build (run dune build -p foo))
  > EOF

  $ build_pkg foo
  $ cat _build/_private/default/.pkg/foo/target/share/foo/info
  DUNE_WORKSPACE=unset
  FROM_OUTER_WORKSPACE=unset
  FROM_PKG_WORKSPACE=unset

  $ make_lockpkg foo <<EOF
  > (version 0.0.4)
  > (source (copy $PWD/foo-src))
  > (dune)
  > EOF

  $ build_pkg foo
  $ cat _build/_private/default/.pkg/foo/target/share/foo/info
  DUNE_WORKSPACE=unset
  FROM_OUTER_WORKSPACE=unset
  FROM_PKG_WORKSPACE=unset
