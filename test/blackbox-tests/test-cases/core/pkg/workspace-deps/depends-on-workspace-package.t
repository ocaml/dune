A lock-dir package depends on a workspace package.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > (package (name app) (depends mylock))
  > EOF

  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name myws) (modules myws))
  > (executable (name ws_tool) (public_name ws-tool) (package myws) (modules ws_tool) (libraries myws))
  > EOF
  $ cat > src/myws.ml <<EOF
  > let x = 41
  > EOF
  $ cat > src/ws_tool.ml <<EOF
  > let () = Printf.printf "ws:%d\n" Myws.x
  > EOF

The lock dir contains one package "mylock" that declares "myws" as a
dependency, compiles a library against myws via OCAMLPATH, and invokes ws-tool
via PATH:

  $ sources="$TMPDIR/ws_dep_sources"
  $ mkdir -p "$sources/mylock"

  $ cat > "$sources/mylock/build.sh" <<'EOF'
  > #!/bin/sh
  > set -eu
  > out="$(ws-tool)"
  > cat > mylock.ml <<ML
  > let v = "$out+" ^ string_of_int (Myws.x + 1)
  > ML
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/myws" ]; then echo "$d/myws"; break; fi
  > done)"
  > ocamlc -I "$libdir" -c mylock.ml
  > ocamlc -a -o mylock.cma mylock.cmo
  > ocamlopt -I "$libdir" -c mylock.ml
  > ocamlopt -a -o mylock.cmxa mylock.cmx
  > cat > META <<META
  > requires = "myws"
  > archive(byte) = "mylock.cma"
  > archive(native) = "mylock.cmxa"
  > META
  > cat > mylock.install <<INST
  > lib: [ "META" "mylock.cmi" "mylock.cma" "mylock.cmx" "mylock.cmxa" "mylock.a" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (source (copy "$sources/mylock"))
  > (build (run sh build.sh))
  > EOF

A workspace executable links "mylock":

  $ mkdir app
  $ cat > app/dune <<EOF
  > (executable
  >  (public_name app)
  >  (package app)
  >  (libraries mylock))
  > (rule
  >  (alias check)
  >  (deps (package mylock))
  >  (action (run ./app.exe)))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = Printf.printf "opaque=%s\n" Mylock.v
  > EOF

  $ dune build @check 2>&1
  opaque=ws:41+42

Editing the workspace library updates both the tool run by the locked recipe
and the library linked into the final executable, without relocking.

  $ echo 'let x = 50' > src/myws.ml
  $ dune build @check
  opaque=ws:50+51
