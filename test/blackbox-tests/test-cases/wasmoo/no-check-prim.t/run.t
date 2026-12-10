Compilation using WasmOO

  $ fixture=../../../utils/js-compiler-fixtures/technologic
  $ cp "$fixture/common/bin/"* "$fixture/wasm/bin/"* bin/
  $ cp "$fixture/common/lib/"* "$fixture/wasm/lib/"* lib/
  $ dune build bin/technologic.bc.wasm.js @install
  $ dune trace cat | jq_dune -r '
  >   processes
  > | select(.args.prog | test("wasm_of_ocaml$"))
  > | .args | targets | .[] | sub("^_build/[^/]+/"; "")' | sort
  .js/effects=jspi/js_of_ocaml-compiler.runtime/jsoo_runtime.wasma
  .js/effects=jspi/js_of_ocaml/js_of_ocaml.wasma
  .js/effects=jspi/stdlib/std_exit.wasmo
  .js/effects=jspi/stdlib/stdlib.wasma
  bin/.technologic.eobjs/jsoo/dune__exe.wasmo
  bin/.technologic.eobjs/jsoo/dune__exe__Technologic.wasmo
  bin/.technologic.eobjs/jsoo/dune__exe__Z.wasmo
  bin/.technologic.eobjs/jsoo/runtime.bc.runtime.wasma
  bin/technologic.bc.wasm.assets
  bin/technologic.bc.wasm.js
  lib/.x.objs/jsoo/effects=jspi/x.wasma
  $ node ./_build/default/bin/technologic.bc.wasm.js
  buy it
  use it
  break it
  fix it
  $ dune build bin/technologic.bc.wasm.js @install --profile release
  $ node ./_build/default/bin/technologic.bc.wasm.js
  buy it
  use it
  break it
  fix it
  $ cat >dune-workspace <<EOF
  > (lang dune 3.17)
  > (context
  >   (default (disable_dynamically_linked_foreign_archives true)))
  > EOF
  $ dune build bin/technologic.bc.wasm.js @install --profile dev
  $ dune build bin/technologic.bc.wasm.js @install --profile release
