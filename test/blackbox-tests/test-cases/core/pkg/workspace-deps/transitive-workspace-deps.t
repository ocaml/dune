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
  ws_b_installed=true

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

  $ dune build _build/_private/default/.pkg/mylock/target

Case 3: locked package `base` depends on workspace package `ws_mid`, which
depends on locked package `csexp` (and has a `:with-test` dependency on
`test_only_locked` that depends on `base`). Building `base` must make `csexp`
available (on `OCAMLPATH` and built beforehand) without pulling in
`test_only_locked`:

  $ cd ..
  $ mkdir case3
  $ cd case3
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package
  >  (name ws_mid)
  >  (depends csexp (test_only_locked :with-test)))
  > EOF
  $ mkdir ws_mid
  $ cat > ws_mid/dune <<EOF
  > (library
  >  (public_name ws_mid)
  >  (modes byte)
  >  (libraries csexp))
  > EOF
  $ cat > ws_mid/ws_mid.ml <<EOF
  > let wrap s = Csexp.atom s
  > EOF

  $ sources3="$TMPDIR/ws_locked_dep_sources"
  $ mkdir -p "$sources3/csexp" "$sources3/base"
  $ cat > "$sources3/csexp/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > cat > csexp.ml <<ML
  > let atom s = "(" ^ s ^ ")"
  > ML
  > ocamlc -a -o csexp.cma csexp.ml
  > cat > META <<META
  > archive(byte) = "csexp.cma"
  > META
  > cat > csexp.install <<INST
  > lib: [ "META" "csexp.cmi" "csexp.cma" ]
  > INST
  > EOF
  $ cat > "$sources3/base/dune-project" <<'EOF'
  > (lang dune 3.20)
  > (package (name base))
  > EOF
  $ cat > "$sources3/base/dune" <<'EOF'
  > (executable
  >  (name base_tool)
  >  (public_name base-tool)
  >  (package base)
  >  (modes byte)
  >  (libraries ws_mid))
  > EOF
  $ cat > "$sources3/base/base_tool.ml" <<'EOF'
  > let () = print_endline (Ws_mid.wrap "ok")
  > EOF

  $ make_lockdir
  $ make_lockpkg csexp <<EOF
  > (version 0.0.1)
  > (source (copy "$sources3/csexp"))
  > (build (run sh build.sh))
  > EOF
  $ make_lockpkg test_only_locked <<EOF
  > (version 0.0.1)
  > (depends base)
  > (build (run echo "should not build"))
  > EOF
  $ make_lockpkg base <<EOF
  > (version 0.0.1)
  > (depends ws_mid)
  > (source (copy "$sources3/base"))
  > (build (run dune build -p base))
  > EOF

  $ dune build _build/_private/default/.pkg/base/target 2>&1 | censor
  File "dune.lock/base.pkg", line 4, characters 12-16:
  4 | (build (run dune build -p base))
                  ^^^^
  Error: Logs for package base
  File "$PWD/_build/_private/default/.packages/$DIGEST/lib/ws_mid/dune-package", line 10, characters 11-16:
  10 |  (requires csexp)
                  ^^^^^
  Error: Library "csexp" not found.
  -> required by library "ws_mid" in
     $PWD/_build/_private/default/.packages/$DIGEST/lib/ws_mid
  -> required by executable base_tool in dune:2
  -> required by _build/default/.base_tool.eobjs/byte/dune__exe__Base_tool.cmo
  -> required by _build/default/base_tool.bc
  -> required by _build/install/default/bin/base-tool
  -> required by _build/default/base.install
  -> required by alias install
  
  [1]
  $ _build/_private/default/.pkg/base/target/bin/base-tool
  _build/_private/default/.pkg/base/target/bin/base-tool: No such file or directory
  [127]

Case 4: alternating chain `l_top` (locked) -> `ws_1` (workspace) -> `l_mid`
(locked) -> `ws_0` (workspace). Building `l_top` must transitively make
`ws_1`, `l_mid`, and `ws_0` all available:

  $ cd ..
  $ mkdir case4
  $ cd case4
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws_0))
  > (package (name ws_1) (depends l_mid))
  > EOF
  $ mkdir ws_0 ws_1
  $ cat > ws_0/dune <<EOF
  > (library (public_name ws_0) (modes byte))
  > EOF
  $ cat > ws_0/ws_0.ml <<EOF
  > let v = "ws0"
  > EOF
  $ cat > ws_1/dune <<EOF
  > (library (public_name ws_1) (modes byte) (libraries l_mid))
  > EOF
  $ cat > ws_1/ws_1.ml <<EOF
  > let v = L_mid.v ^ "+ws1"
  > EOF

  $ sources4="$TMPDIR/ws_alternating_sources"
  $ mkdir -p "$sources4/l_mid" "$sources4/l_top"
  $ cat > "$sources4/l_mid/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/ws_0" ]; then echo "$d/ws_0"; break; fi
  > done)"
  > cat > l_mid.ml <<ML
  > let v = Ws_0.v ^ "+lmid"
  > ML
  > ocamlc -I "$libdir" -a -o l_mid.cma l_mid.ml
  > cat > META <<META
  > requires = "ws_0"
  > archive(byte) = "l_mid.cma"
  > META
  > cat > l_mid.install <<INST
  > lib: [ "META" "l_mid.cmi" "l_mid.cma" ]
  > INST
  > EOF
  $ cat > "$sources4/l_top/dune-project" <<'EOF'
  > (lang dune 3.20)
  > (package (name l_top))
  > EOF
  $ cat > "$sources4/l_top/dune" <<'EOF'
  > (executable
  >  (name l_top_tool)
  >  (public_name l-top-tool)
  >  (package l_top)
  >  (modes byte)
  >  (libraries ws_1))
  > EOF
  $ cat > "$sources4/l_top/l_top_tool.ml" <<'EOF'
  > let () = print_endline (Ws_1.v ^ "+ltop")
  > EOF

  $ make_lockdir
  $ make_lockpkg l_mid <<EOF
  > (version 0.0.1)
  > (depends ws_0)
  > (source (copy "$sources4/l_mid"))
  > (build (run sh build.sh))
  > EOF
  $ make_lockpkg l_top <<EOF
  > (version 0.0.1)
  > (depends ws_1)
  > (source (copy "$sources4/l_top"))
  > (build (run dune build -p l_top))
  > EOF

  $ dune build _build/_private/default/.pkg/l_top/target 2>&1 | censor
  File "dune.lock/l_top.pkg", line 4, characters 12-16:
  4 | (build (run dune build -p l_top))
                  ^^^^
  Error: Logs for package l_top
  File "$PWD/_build/_private/default/.packages/$DIGEST/lib/ws_1/dune-package", line 10, characters 11-16:
  10 |  (requires l_mid)
                  ^^^^^
  Error: Library "l_mid" not found.
  -> required by library "ws_1" in
     $PWD/_build/_private/default/.packages/$DIGEST/lib/ws_1
  -> required by executable l_top_tool in dune:2
  -> required by
     _build/default/.l_top_tool.eobjs/byte/dune__exe__L_top_tool.cmo
  -> required by _build/default/l_top_tool.bc
  -> required by _build/install/default/bin/l-top-tool
  -> required by _build/default/l_top.install
  -> required by alias install
  
  [1]
  $ _build/_private/default/.pkg/l_top/target/bin/l-top-tool
  _build/_private/default/.pkg/l_top/target/bin/l-top-tool: No such file or directory
  [127]
