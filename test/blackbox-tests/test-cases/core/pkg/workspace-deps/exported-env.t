A locked package depends on a workspace package and references %{pkg:...} in
its exported_env. Expanding exported_env during package resolution must not
trigger building the workspace package (which would cycle through Scope.DB).

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > EOF

  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name myws))
  > (install (package myws) (section share) (files data.txt))
  > EOF
  $ cat > src/myws.ml <<EOF
  > let x = 1
  > EOF
  $ echo "hello" > src/data.txt

  $ make_lockdir
  $ make_lockpkg mylock <<'EOF'
  > (version 0.0.1)
  > (depends myws)
  > (exported_env (= MY_WS_SHARE %{pkg:myws:share}))
  > (build
  >  (system "cat %{pkg:myws:share}/data.txt"))
  > EOF
  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends mylock)
  > (build
  >  (system "cat \"$MY_WS_SHARE/data.txt\""))
  > EOF

  $ build_pkg consumer
  Error: Dependency cycle between:
     - package consumer
  -> lock directory environment for context "default"
  -> base environment for context "default"
  -> loading findlib for context "default"
  -> loading the OCaml compiler for context "default"
  -> Computing closure for package "mylock"
  -> - package mylock
  -> - package consumer
  -> required by _build/_private/default/.pkg/consumer/target
  [1]
