Transitive workspace dependencies of locked packages:
- A workspace package defined via a `.opam` file (without listing its
dependencies in `dune-project`) should still contribute its transitive
workspace dependencies to the install layout.
- `:with-test` dependencies of a workspace package should not be pulled into
a locked package's install layout (otherwise a test package depending on the
locked package causes a cycle).

Case 1: locked package `mylock` depends on `ws_a`, which is defined via
`ws_a.opam` and depends on workspace package `ws_b`.

  $ mkdir case1
  $ cd case1
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ cat > ws_a.opam <<EOF
  > opam-version: "2.0"
  > depends: [ "ws_b" ]
  > EOF
  $ cat > ws_b.opam <<EOF
  > opam-version: "2.0"
  > EOF
  $ cat > dune <<EOF
  > (library (public_name ws_b) (modules ws_b))
  > (library (public_name ws_a) (modules ws_a) (libraries ws_b))
  > EOF
  $ cat > ws_b.ml <<EOF
  > let x = 42
  > EOF
  $ cat > ws_a.ml <<EOF
  > let y = Ws_b.x
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends ws_a)
  > (build
  >  (system "echo ws_b_installed=%{pkg:ws_b:installed} > out.txt"))
  > (install
  >  (system "mkdir -p %{share}/mylock && cp out.txt %{share}/mylock/"))
  > EOF

  $ dune build _build/_private/default/.pkg/mylock/target
  $ cat _build/_private/default/.pkg/mylock/target/share/mylock/out.txt
  ws_b_installed=false

Case 2: `ws_a` has a `:with-test` dependency on `ws_test`, which itself
depends on `mylock`. Building `mylock` must not pull `ws_test` into the
install layout (which would cycle).

  $ cd ..
  $ mkdir case2
  $ cd case2
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name ws_a)
  >  (depends (ws_test :with-test)))
  > (package
  >  (name ws_test)
  >  (depends mylock))
  > EOF
  $ mkdir ws_a ws_test
  $ cat > ws_a/dune <<EOF
  > (library (public_name ws_a) (modules ws_a))
  > EOF
  $ cat > ws_a/ws_a.ml <<EOF
  > let x = 1
  > EOF
  $ cat > ws_test/dune <<EOF
  > (executable (public_name ws_test) (package ws_test) (modes byte) (modules ws_test) (libraries mylock))
  > EOF
  $ cat > ws_test/ws_test.ml <<EOF
  > let () = ignore Mylock.v
  > EOF

  $ sources="$TMPDIR/ws_test_cycle_sources"
  $ mkdir -p "$sources/mylock"
  $ cat > "$sources/mylock/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > cat > mylock.ml <<ML
  > let v = 1
  > ML
  > ocamlc -a -o mylock.cma mylock.ml
  > cat > META <<META
  > archive(byte) = "mylock.cma"
  > META
  > cat > mylock.install <<INST
  > lib: [ "META" "mylock.cmi" "mylock.cma" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends ws_a)
  > (source (copy "$sources/mylock"))
  > (build (run sh build.sh))
  > EOF

  $ dune build _build/_private/default/.pkg/mylock/target 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.pkg/mylock/target
  -> _build/_private/default/.packages/$DIGEST/bin/ws_test
  -> _build/_private/default/.pkg/mylock/target
  [1]
