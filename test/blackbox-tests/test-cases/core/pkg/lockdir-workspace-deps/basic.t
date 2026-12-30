A lock-dir package depends on a workspace library package.

  $ make_workspace_lib_package

The lock dir contains one package "consumer" that declares
"workspace-lib" as a dependency:

  $ make_lockdir
  $ make_lockpkg consumer <<EOF
  > (version 0.0.1)
  > (depends workspace-lib)
  > (build (run echo "building consumer"))
  > EOF

A rule depends on the lock-dir package:

  $ write_lockdir_consumer_rule

Lock-dir validation recognises workspace packages as valid dependency targets:

  $ dune build out 2>&1
  building consumer

A workspace package named dune needs consumer for its development setup. The
opaque recipe's dependency on the dune build tool must not close a cycle back
to the workspace package.

  $ cat >> dune-project <<'EOF'
  > (package
  >  (name dune)
  >  (allow_empty)
  >  (depends (consumer :with-dev-setup)))
  > EOF
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (lock_dir
  >  (solver_env (with-dev-setup true)))
  > EOF
  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends workspace-lib dune)
  > (build
  >  (progn
  >   (run dune --version)
  >   (run echo "building consumer with the running dune")))
  > EOF
  $ dune build out >build-output 2>&1
  $ grep '^building consumer' build-output
  building consumer with the running dune

The same tool dependency must not expose workspace development dependencies
when resolving the libraries of a mounted package.

  $ mkdir _native
  $ (cd _native && make_dune_project_with_package 3.26 native)
  $ cat > _native/dune <<'EOF'
  > (library
  >  (public_name native)
  >  (libraries compiler-libs.common))
  > EOF
  $ echo 'let value = 1' > _native/native.ml
  $ make_dune_source_lockpkg native native "$PWD/_native"
  $ echo '(depends dune)' | append_to_lockpkg native
  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends workspace-lib native dune)
  > (build (run echo "building consumer with native"))
  > EOF
  $ build_pkg consumer 2>&1 | censor
  building consumer with native

Inactive conditional workspace dependencies do not become materialisation roots.

  $ make_named_package_project workspace-lib 3.26 '(absent (= :os "never"))'
  $ dune build out
