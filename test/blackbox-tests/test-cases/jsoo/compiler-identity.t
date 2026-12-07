An executable selecting its own js_of_ocaml must not link shared artifacts
(stdlib, runtime, library archives) built by another compiler.

  $ make_dune_project 3.25
  $ mkdir tools lib b
  $ cat > tools/first <<'EOF'
  > #!/bin/sh
  > [ "$1" = --version ] && { echo 6.0; exit; }
  > while [ "$1" != -o ]; do shift; done
  > touch "$2"
  > EOF
  $ chmod +x tools/first
  $ cp tools/first tools/second
  $ echo '(env (_ (binaries (tools/first as js_of_ocaml))))' > dune
  $ echo '(library (name shared))' > lib/dune
  $ echo 'let value = 42' > lib/shared.ml
  $ cat > b/dune <<'EOF'
  > (env (_ (binaries (../tools/second as js_of_ocaml))))
  > (executable (name main) (modes js) (libraries shared))
  > EOF
  $ echo 'let () = print_int Shared.value' > b/main.ml

Every JavaScript artifact linked into b/main.bc.js should be built by second:

  $ dune build b/main.bc.js
  $ dune trace cat | jq_dune -r '
  >   processes | .args
  >   | select((.prog | endswith("js_of_ocaml")) and .target_files != null)
  >   | "\(.dir) \(.prog) \(.target_files[0] | sub("/[0-9a-f]{32}/"; "/<digest>/"))"' |
  > while read dir prog target; do
  >   echo "$(basename $(readlink -f $dir/$prog)): ${target#_build/default/}"
  > done | sort
  first: .js/default/.runtime/<digest>/runtime.bc.runtime.js
  first: .js/default/stdlib/std_exit.cmo.js
  first: .js/default/stdlib/stdlib.cma.js
  first: lib/.shared.objs/jsoo/default/shared.cma.js
  second: b/.main.eobjs/jsoo/dune__exe__Main.cmo.js
  second: b/main.bc.js
