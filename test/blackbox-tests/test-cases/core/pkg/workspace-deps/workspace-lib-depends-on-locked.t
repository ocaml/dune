A workspace public library `app_lib` depends on a locked library `mylock`,
which in turn depends on another workspace library `ws_base`.

Computing `META.ws_base` via `Scope.DB.lib_entries_of_package` must only
resolve libraries belonging to `ws_base`, not every library in the workspace
(otherwise resolving `app_lib` forces `mylock`, cycling with `META.ws_base`).

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws_base))
  > (package (name app_lib) (depends mylock))
  > EOF

  $ mkdir ws_base app_lib app
  $ cat > ws_base/dune <<EOF
  > (library (public_name ws_base) (modules ws_base))
  > EOF
  $ cat > ws_base/ws_base.ml <<EOF
  > let x = 41
  > EOF

  $ cat > app_lib/dune <<EOF
  > (library (public_name app_lib) (modules app_lib) (libraries mylock))
  > EOF
  $ cat > app_lib/app_lib.ml <<EOF
  > let y = Mylock.v + 1
  > EOF

  $ cat > app/dune <<EOF
  > (executable (name app) (modes byte) (libraries app_lib))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = Printf.printf "%d\n" App_lib.y
  > EOF

  $ sources="$TMPDIR/ws_lib_locked_sources"
  $ mkdir -p "$sources/mylock"
  $ cat > "$sources/mylock/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/ws_base" ]; then echo "$d/ws_base"; break; fi
  > done)"
  > cat > mylock.ml <<ML
  > let v = Ws_base.x
  > ML
  > ocamlc -I "$libdir" -a -o mylock.cma mylock.ml
  > cat > META <<META
  > requires = "ws_base"
  > archive(byte) = "mylock.cma"
  > META
  > cat > mylock.install <<INST
  > lib: [ "META" "mylock.cmi" "mylock.cma" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends ws_base)
  > (source (copy "$sources/mylock"))
  > (build (run sh build.sh))
  > EOF

  $ dune exec ./app/app.bc 2>&1 | censor
  Error: Dependency cycle between:
     library "app_lib" in _build/default/app_lib
  -> _build/default/META.ws_base
  -> _build/_private/default/.packages/$DIGEST/lib/ws_base/META
  -> _build/_private/default/.pkg/mylock/target
  -> library "app_lib" in _build/default/app_lib
  [1]
