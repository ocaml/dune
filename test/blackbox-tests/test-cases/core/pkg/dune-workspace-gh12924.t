Demonstrate ocaml/dune#12924:

Outer DUNE_WORKSPACE leaks into package builds running nested dune, and a
dune-workspace file inside a dependency package's source tree is loaded by
nested dune invocations.

Use the compiler slot to keep foo on the nested build path instead of
mounting its Dune project.

  $ make_lockdir
  $ echo '(ocaml foo)' >> dune.lock/lock.dune

  $ cat > dune-workspace.custom <<'EOF'
  > (lang dune 3.26)
  > (env
  >  (_
  >   (env-vars
  >    (FROM_OUTER_WORKSPACE yes))))
  > EOF

Create a package source tree that builds with dune and records whether outer
or package-local workspace settings leaked into its build.

  $ make_dune_project 3.26
  $ echo '(dirs :standard \ foo-src)' > dune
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

A relative DUNE_WORKSPACE leaks into the sandbox where the file does not exist:

  $ DUNE_WORKSPACE=dune-workspace.custom build_pkg foo 2>&1 | censor
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]

An absolute DUNE_WORKSPACE leaks the outer workspace configuration into the
nested dune build:

  $ DUNE_WORKSPACE="$PWD/dune-workspace.custom" build_pkg foo
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]
  $ cat "$pkg_root/foo/_install/share/foo/info"
  cat: _build/default/.pkg/foo/_install/share/foo/info: No such file or directory
  [1]

Same with (dune) build command:

  $ make_lockpkg foo <<EOF
  > (version 0.0.2)
  > (source (copy $PWD/foo-src))
  > (dune)
  > EOF

  $ DUNE_WORKSPACE=dune-workspace.custom build_pkg foo 2>&1 | censor
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]

  $ DUNE_WORKSPACE="$PWD/dune-workspace.custom" build_pkg foo
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]
  $ cat "$pkg_root/foo/_install/share/foo/info"
  cat: _build/default/.pkg/foo/_install/share/foo/info: No such file or directory
  [1]

A dune-workspace file inside the package's own source tree is also loaded by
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
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]
  $ cat "$pkg_root/foo/_install/share/foo/info"
  cat: _build/default/.pkg/foo/_install/share/foo/info: No such file or directory
  [1]

  $ make_lockpkg foo <<EOF
  > (version 0.0.4)
  > (source (copy $PWD/foo-src))
  > (dune)
  > EOF

  $ build_pkg foo
  Error: Dependency cycle between:
     _build/default/.dune/configurator
  -> loading the OCaml compiler for context "default"
  -> _build/default/.dune/configurator
  [1]
  $ cat "$pkg_root/foo/_install/share/foo/info"
  cat: _build/default/.pkg/foo/_install/share/foo/info: No such file or directory
  [1]
