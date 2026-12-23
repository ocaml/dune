Reproduce a Findlib lookup cycle when locked packages `utop -> bridge -> ws`
depend on a workspace library `ws`:
- When `ws` depends on `unix` (stdlib/builtin), Findlib scans `utop/target/lib`
first, triggering a build of `utop -> bridge -> ws`.
- When `ws` checks for a missing optional library via `(select ...)`, scanning
`utop/target/lib` triggers the same cycle.
- Meanwhile, a workspace executable linking `utop` must still resolve `utop`
and `bridge` cleanly.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws))
  > (package (name app) (depends utop))
  > EOF

  $ mkdir ws app
  $ cat > ws/dune <<EOF
  > (library
  >  (public_name ws)
  >  (modes byte)
  >  (libraries unix))
  > EOF
  $ cat > ws/ws.ml <<EOF
  > let x = Unix.O_RDONLY
  > let msg = "from-ws"
  > EOF

  $ sources="$TMPDIR/ws_findlib_cycle_sources"
  $ mkdir -p "$sources/bridge" "$sources/utop"

  $ cat > "$sources/bridge/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/ws" ]; then echo "$d/ws"; break; fi
  > done)"
  > cat > bridge.ml <<ML
  > let msg = "bridge+" ^ Ws.msg
  > ML
  > ocamlc -I "$libdir" -a -o bridge.cma bridge.ml
  > cat > META <<META
  > requires = "ws"
  > archive(byte) = "bridge.cma"
  > META
  > cat > bridge.install <<INST
  > lib: [ "META" "bridge.cmi" "bridge.cma" ]
  > INST
  > EOF

  $ cat > "$sources/utop/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/bridge" ]; then echo "$d/bridge"; break; fi
  > done)"
  > wsdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/ws" ]; then echo "$d/ws"; break; fi
  > done)"
  > cat > utop.ml <<ML
  > let msg = "utop+" ^ Bridge.msg
  > ML
  > ocamlc -I "$libdir" -I "$wsdir" -a -o utop.cma utop.ml
  > cat > META <<META
  > requires = "bridge"
  > archive(byte) = "utop.cma"
  > META
  > cat > utop.install <<INST
  > lib: [ "META" "utop.cmi" "utop.cma" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg bridge <<EOF
  > (version 0.0.1)
  > (depends ws)
  > (source (copy "$sources/bridge"))
  > (build (run sh build.sh))
  > EOF
  $ make_lockpkg utop <<EOF
  > (version 0.0.1)
  > (depends bridge)
  > (source (copy "$sources/utop"))
  > (build (run sh build.sh))
  > EOF

  $ cat > app/dune <<EOF
  > (executable
  >  (name app)
  >  (modes byte)
  >  (libraries utop))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = print_endline Utop.msg
  > EOF

Case 1: `ws` depends on `unix`:

  $ dune build ws/ws.cma 2>&1 | censor
  Error: Dependency cycle between:
     library "ws" in _build/default/ws
  -> _build/default/META.ws
  -> _build/_private/default/.packages/$DIGEST/lib/ws/META
  -> _build/_private/default/.pkg/bridge/target/cookie
  -> Computing closure for package "utop"
  -> _build/_private/default/.pkg/utop/target
  -> library "ws" in _build/default/ws
  [1]
  $ dune exec ./app/app.bc 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.pkg/utop/target
  -> library "ws" in _build/default/ws
  -> _build/default/META.ws
  -> _build/_private/default/.packages/$DIGEST/lib/ws/META
  -> _build/_private/default/.pkg/bridge/target/cookie
  -> Computing closure for package "utop"
  -> _build/_private/default/.pkg/utop/target
  [1]

Case 2: `ws` also uses a missing optional library via `(select ...)`:

  $ cat > ws/dune <<EOF
  > (library
  >  (public_name ws)
  >  (modes byte)
  >  (libraries
  >   unix
  >   (select opt.ml from
  >    (missing_opt -> opt.yes.ml)
  >    (-> opt.no.ml))))
  > EOF
  $ cat > ws/opt.yes.ml <<EOF
  > let tag = "yes"
  > EOF
  $ cat > ws/opt.no.ml <<EOF
  > let tag = "no"
  > EOF
  $ cat > ws/ws.ml <<EOF
  > let x = Unix.O_RDONLY
  > let msg = "from-ws-" ^ Opt.tag
  > EOF

  $ dune build ws/ws.cma 2>&1 | censor
  Error: Dependency cycle between:
     library "ws" in _build/default/ws
  -> _build/default/META.ws
  -> _build/_private/default/.packages/$DIGEST/lib/ws/META
  -> _build/_private/default/.pkg/bridge/target/cookie
  -> Computing closure for package "utop"
  -> _build/_private/default/.pkg/utop/target
  -> library "ws" in _build/default/ws
  [1]
  $ dune exec ./app/app.bc 2>&1 | censor
  Error: Dependency cycle between:
     _build/_private/default/.pkg/utop/target
  -> library "ws" in _build/default/ws
  -> _build/default/META.ws
  -> _build/_private/default/.packages/$DIGEST/lib/ws/META
  -> _build/_private/default/.pkg/bridge/target/cookie
  -> Computing closure for package "utop"
  -> _build/_private/default/.pkg/utop/target
  [1]
