When a locked library requires a workspace deprecated_library_name (`old_ws`
redirecting to `helper`), Dune should redirect to `public_libs` so `helper`
resolves to the workspace library rather than an overlapping installed library
in Findlib.

  $ mkdir -p external_helper external_bundle
  $ cat >external_helper/helper.ml <<EOF
  > let origin = "installed"
  > EOF
  $ cat >external_helper/META <<EOF
  > archive(byte) = "helper.cma"
  > EOF
  $ cat >external_helper/ext_helper.install <<EOF
  > lib_root: [
  >   "META" {"helper/META"}
  >   "helper.cma" {"helper/helper.cma"}
  >   "helper.cmi" {"helper/helper.cmi"}
  > ]
  > EOF

  $ cat >external_bundle/build.sh <<'EOF'
  > #!/bin/sh
  > set -eu
  > libdir="$(echo "$OCAMLPATH" | tr ':' '\n' | while read -r d; do
  >   if [ -d "$d/helper" ]; then echo "$d/helper"; break; fi
  > done)"
  > cat >bundle.ml <<ML
  > let msg () = Helper.origin
  > ML
  > ocamlc -I "$libdir" -a -o bundle.cma bundle.ml
  > cat >META <<META
  > requires = "old_ws"
  > archive(byte) = "bundle.cma"
  > META
  > cat >bundle.install <<INST
  > lib: [ "META" "bundle.cma" "bundle.cmi" ]
  > INST
  > EOF

  $ make_lockdir
  $ make_lockpkg ext_helper <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/external_helper))
  > (build (run ocamlc -a -o helper.cma helper.ml))
  > EOF
  $ make_lockpkg bundle <<EOF
  > (version 0.0.1)
  > (depends helper old_ws)
  > (source (copy $PWD/external_bundle))
  > (build (run sh build.sh))
  > EOF

  $ make_dune_project 3.26
  $ cat >dune <<EOF
  > (dirs (:standard \ external_helper external_bundle))
  > EOF

  $ mkdir ws_helper app
  $ cat >ws_helper/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name ws_helper))
  > (package (name old_ws))
  > (package (name helper))
  > EOF
  $ cat >ws_helper/dune <<EOF
  > (library
  >  (public_name helper)
  >  (name helper))
  > (deprecated_library_name
  >  (old_public_name old_ws)
  >  (new_public_name helper))
  > EOF
  $ cat >ws_helper/helper.ml <<EOF
  > let origin = "workspace"
  > EOF

  $ cat >app/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name app))
  > EOF
  $ cat >app/dune <<EOF
  > (executable
  >  (name app)
  >  (modes byte)
  >  (libraries bundle))
  > EOF
  $ cat >app/app.ml <<EOF
  > let () = print_endline (Bundle.msg ())
  > EOF

  $ dune exec ./app/app.bc
  Error: Conflict between the following libraries:
  - "helper" in _build/default/ws_helper
  - "helper" in _build/_private/default/.pkg/ext_helper/target/lib/helper
    -> required by library "bundle" in
       _build/_private/default/.pkg/bundle/target/lib/bundle
  -> required by executable app in app/dune:2
  -> required by _build/default/app/.app.eobjs/byte/dune__exe__App.cmo
  -> required by _build/default/app/app.bc
  [1]
