Test overlapping libraries when a locked package installs a library that is
also defined as a public library in the workspace.

Create a locked package `bundle` that installs two Findlib libraries:
- `helper` (returning `"installed"`)
- `bundle` (whose META has `requires = "helper"` and returns `Helper.origin`)

  $ mkdir -p external_bundle/helper external_bundle/bundle
  $ cat >external_bundle/helper/helper.ml <<EOF
  > let origin = "installed"
  > EOF
  $ cat >external_bundle/helper/META <<EOF
  > archive(byte) = "helper.cma"
  > EOF
  $ cat >external_bundle/bundle/bundle.ml <<EOF
  > let msg () = Helper.origin
  > EOF
  $ cat >external_bundle/bundle/META <<EOF
  > requires = "helper"
  > archive(byte) = "bundle.cma"
  > EOF
  $ cat >external_bundle/bundle.install <<EOF
  > lib_root: [
  >   "helper/META" {"helper/META"}
  >   "helper/helper.cma" {"helper/helper.cma"}
  >   "helper/helper.cmi" {"helper/helper.cmi"}
  >   "bundle/META" {"bundle/META"}
  >   "bundle/bundle.cma" {"bundle/bundle.cma"}
  >   "bundle/bundle.cmi" {"bundle/bundle.cmi"}
  > ]
  > EOF

  $ make_lockdir
  $ make_lockpkg bundle <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/external_bundle))
  > (build
  >  (progn
  >   (run ocamlc -a -o helper/helper.cma helper/helper.ml)
  >   (run ocamlc -I helper -a -o bundle/bundle.cma bundle/bundle.ml)))
  > EOF

Define a workspace project with a public library also named `helper`
(returning `"workspace"`), and a separate workspace project with an
executable using `bundle`:

  $ make_dune_project 3.26
  $ cat >dune <<EOF
  > (dirs (:standard \ external_bundle))
  > EOF

  $ mkdir ws_helper app
  $ cat >ws_helper/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name helper))
  > EOF
  $ cat >ws_helper/dune <<EOF
  > (library
  >  (public_name helper)
  >  (name helper))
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

1. By default, Dune reports a conflict between the workspace `helper` and the
installed `helper` required by `bundle`:

  $ dune build ./app/app.bc
  File "_none_", line 1:
  Error: Files ../_private/default/.pkg/bundle/target/lib/bundle/bundle.cma(Bundle)
         and ws_helper/helper.cma(Helper)
         make inconsistent assumptions over interface Helper
  [1]

2. With `(allow_overlapping_dependencies)`, Dune builds and links the
installed `helper`:

  $ cat >app/dune <<EOF
  > (executable
  >  (name app)
  >  (modes byte)
  >  (allow_overlapping_dependencies)
  >  (libraries bundle))
  > EOF
  $ dune exec ./app/app.bc
  File "_none_", line 1:
  Error: Files ../_private/default/.pkg/bundle/target/lib/bundle/bundle.cma(Bundle)
         and ws_helper/helper.cma(Helper)
         make inconsistent assumptions over interface Helper
  [1]

3. When the workspace `helper` is disabled with `(enabled_if false)`, Dune
resolves `bundle`'s dependency to the installed `helper`:

  $ cat >ws_helper/dune <<EOF
  > (library
  >  (public_name helper)
  >  (name helper)
  >  (enabled_if false))
  > EOF
  $ cat >app/dune <<EOF
  > (executable
  >  (name app)
  >  (modes byte)
  >  (libraries bundle))
  > EOF
  $ dune exec ./app/app.bc
  File "_build/_private/default/.pkg/bundle/target/lib/bundle/META", line 1, characters 0-0:
  Error: Library "helper" not found.
  -> required by library "bundle" in
     _build/_private/default/.pkg/bundle/target/lib/bundle
  -> required by executable app in app/dune:2
  -> required by _build/default/app/.app.eobjs/byte/dune__exe__App.cmo
  -> required by _build/default/app/app.bc
  [1]
