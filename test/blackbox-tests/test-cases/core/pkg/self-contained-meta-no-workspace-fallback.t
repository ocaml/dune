A self-contained lock directory must not resolve a locked library's Findlib
META `requires` to a public library that only exists in the workspace.

  $ mkdir -p external_bundle
  $ cat > external_bundle/bundle.ml <<EOF
  > let msg = "bundle"
  > EOF
  $ cat > external_bundle/META <<EOF
  > requires = "ws_only"
  > archive(byte) = "bundle.cma"
  > EOF
  $ cat > external_bundle/bundle.install <<EOF
  > lib: [
  >   "META"
  >   "bundle.cma"
  >   "bundle.cmi"
  > ]
  > EOF

  $ make_lockdir
  $ make_lockpkg bundle <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/external_bundle))
  > (build (run ocamlc -a -o bundle.cma bundle.ml))
  > EOF

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws_only))
  > (package (name app))
  > EOF
  $ cat > dune <<EOF
  > (dirs (:standard \ external_bundle))
  > EOF

  $ mkdir ws_only app
  $ cat > ws_only/dune <<EOF
  > (library (public_name ws_only))
  > EOF
  $ cat > ws_only/ws_only.ml <<EOF
  > let x = 1
  > EOF
  $ cat > app/dune <<EOF
  > (executable (name app) (modes byte) (libraries bundle))
  > EOF
  $ cat > app/app.ml <<EOF
  > let () = print_endline Bundle.msg
  > EOF

  $ dune build ./app/app.bc
  File "_build/_private/default/.pkg/bundle/target/lib/bundle/META", line 1, characters 0-0:
  Error: Library "ws_only" not found.
  -> required by library "bundle" in
     _build/_private/default/.pkg/bundle/target/lib/bundle
  -> required by executable app in app/dune:1
  -> required by _build/default/app/.app.eobjs/byte/dune__exe__App.cmo
  -> required by _build/default/app/app.bc
  [1]
