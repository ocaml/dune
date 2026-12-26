Document known structural cycles and limitations when locked packages depend on
workspace packages.

1. A `.config` variable from a workspace-dependent locked package (`l1 -> ws`)
referenced in `l2.exported_env` cycles through `Context.base_env`:

  $ mkdir case1 && cd case1
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > (package (name app) (depends l2))
  > EOF
  $ mkdir ws app
  $ cat > ws/dune <<EOF
  > (install (section share) (package ws) (files data.txt))
  > EOF
  $ echo "ok" > ws/data.txt
  $ make_lockdir
  $ make_lockpkg l1 <<'EOF'
  > (version 0.0.1)
  > (depends ws)
  > (build
  >  (system "echo 'opam-version: \"2.0\"\nvariables { myvar: \"hello\" }' > l1.config"))
  > EOF
  $ make_lockpkg l2 <<'EOF'
  > (version 0.0.1)
  > (depends l1)
  > (exported_env (= FOO %{pkg:l1:myvar}))
  > EOF
  $ cat > app/dune <<EOF
  > (rule
  >  (alias check)
  >  (deps (package l2))
  >  (action (echo "foo=%{env:FOO=missing}\n")))
  > EOF
  $ dune build @check 2>&1 | censor
  Error: Dependency cycle between:
     loading the OCaml compiler for context "default"
  -> _build/_private/default/.pkg/l1/target/cookie
  -> Computing closure for package "l2"
  -> - package l2
  -> lock directory environment for context "default"
  -> base environment for context "default"
  -> loading findlib for context "default"
  -> loading the OCaml compiler for context "default"
  [1]
  $ cd ..

2. Two workspace packages (`ws` and `app`) sharing the same `dune` directory
when `app -> mylock -> ws` cycle because Dune generates rules per directory:

  $ mkdir case2 && cd case2
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > (package (name app) (depends mylock))
  > EOF
  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name ws) (modes byte) (modules ws))
  > (executable (public_name app) (package app) (modes byte) (modules app) (libraries mylock))
  > EOF
  $ cat > src/ws.ml <<EOF
  > let x = 1
  > EOF
  $ cat > src/app.ml <<EOF
  > let () = Printf.printf "%d\n" Mylock.v
  > EOF
  $ sources="$TMPDIR/ws_shared_dir_sources"
  $ mkdir -p "$sources/mylock"
  $ cat > "$sources/mylock/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/ws" ]; then echo "$d/ws"; break; fi
  > done)"
  > cat > mylock.ml <<ML
  > let v = Ws.x
  > ML
  > ocamlc -I "$libdir" -a -o mylock.cma mylock.ml
  > cat > META <<META
  > requires = "ws"
  > archive(byte) = "mylock.cma"
  > META
  > cat > mylock.install <<INST
  > lib: [ "META" "mylock.cmi" "mylock.cma" ]
  > INST
  > EOF
  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends ws)
  > (source (copy "$sources/mylock"))
  > (build (run sh build.sh))
  > EOF
  $ dune build src/app.bc 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.pkg/mylock/target
  -> _build/_private/default/.packages/$DIGEST/lib/ws/ws.cma
  -> _build/_private/default/.pkg/mylock/target
  [1]
  $ cd ..

3. A workspace-dependent locked package (`bridge -> ws`) installing a Findlib
library under a different root name (`alt_lib <> bridge`) is skipped during
Findlib lookup:

  $ mkdir case3 && cd case3
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > (package (name app) (depends bridge))
  > EOF
  $ mkdir ws app
  $ cat > ws/dune <<EOF
  > (library (public_name ws) (modes byte))
  > EOF
  $ cat > ws/ws.ml <<EOF
  > let x = 1
  > EOF
  $ sources3="$TMPDIR/ws_mismatched_findlib"
  $ mkdir -p "$sources3/bridge"
  $ cat > "$sources3/bridge/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > cat > alt_lib.ml <<ML
  > let v = 42
  > ML
  > ocamlc -a -o alt_lib.cma alt_lib.ml
  > cat > META <<META
  > archive(byte) = "alt_lib.cma"
  > META
  > cat > bridge.install <<INST
  > lib_root: [
  >   "META" {"alt_lib/META"}
  >   "alt_lib.cmi" {"alt_lib/alt_lib.cmi"}
  >   "alt_lib.cma" {"alt_lib/alt_lib.cma"}
  > ]
  > INST
  > EOF
  $ make_lockdir
  $ make_lockpkg bridge <<EOF
  > (version 0.0.1)
  > (depends ws)
  > (source (copy "$sources3/bridge"))
  > (build (run sh build.sh))
  > EOF
  $ cat > app/dune <<EOF
  > (executable (name app) (modes byte) (libraries alt_lib))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = Printf.printf "%d\n" Alt_lib.v
  > EOF
  $ dune build app/app.bc 2>&1 | censor
  File "app/dune", line 1, characters 47-54:
  1 | (executable (name app) (modes byte) (libraries alt_lib))
                                                     ^^^^^^^
  Error: Library "alt_lib" not found.
  -> required by _build/default/app/.app.eobjs/byte/dune__exe__App.cmo
  -> required by _build/default/app/app.bc
  [1]
  $ cd ..

4. Undeclared workspace-to-workspace dependency combined with a `:with-test`
scoped binary lookup (`ws1` links `ws2` without declaring `(depends ws2)` in
`dune-project`, `logs -> ws1`, and `(dir ws2)` has `(depends (logs :with-test))`):

  $ mkdir case4 && cd case4
  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws1) (dir ws1))
  > (package (name ws2) (dir ws2) (depends (logs :with-test)))
  > EOF
  $ mkdir ws1 ws2
  $ cat > ws2/dune <<'EOF'
  > (library (public_name ws2) (modes byte))
  > (rule
  >  (target ws2.ml)
  >  (action (with-stdout-to %{target} (run sh -c "echo 'let x = 1'"))))
  > EOF
  $ cat > ws1/dune <<EOF
  > (library (public_name ws1) (modes byte) (libraries ws2))
  > EOF
  $ cat > ws1/ws1.ml <<EOF
  > let y = Ws2.x
  > EOF
  $ make_lockdir
  $ make_lockpkg logs <<EOF
  > (version 0.0.1)
  > (depends ws1)
  > EOF
  $ dune build _build/_private/default/.pkg/logs/target 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.packages/$DIGEST/lib/ws1/ws1.cma
  -> _build/_private/default/.pkg/logs/target/cookie
  -> Loading the binaries of logs, ws2 in the lock directory for "default"
  -> looking up binary "sh" in context "default"
  -> _build/default/ws2/ws2.ml
  -> _build/default/ws2/.ws2.objs/byte/ws2.cmi
  -> _build/default/ws1/.ws1.objs/byte/ws1.cmo
  -> _build/default/ws1/ws1.cma
  -> _build/_private/default/.packages/$DIGEST/lib/ws1/ws1.cma
  -> required by _build/_private/default/.pkg/logs/target
  [1]
  $ cd ..
