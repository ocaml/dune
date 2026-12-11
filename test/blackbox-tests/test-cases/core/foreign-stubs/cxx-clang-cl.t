clang-cl defines both _MSC_VER and __clang__. Dune should use MSVC's C++
flags when the OCaml toolchain uses clang-cl (#17669).

  $ make_dune_project 3.26
  $ cat > windows-clang-cl <<'EOF'
  > #!/bin/sh
  > exec clang-cl --target=x86_64-pc-windows-msvc "$@"
  > EOF
  $ export PATH="$PWD:$PATH"
  $ actual_ocamlc=$(command -v ocamlc)
  $ "$actual_ocamlc" -config > host.config
  $ sed -e 's/^ccomp_type:.*/ccomp_type: msvc/' \
  >     -e 's/^c_compiler:.*/c_compiler: windows-clang-cl/' \
  >     -e 's/^ocamlc_cflags:.*/ocamlc_cflags:/' \
  >     -e 's/^ext_obj:.*/ext_obj: .obj/' host.config > msvc.config
  $ cat > ocamlc-msvc <<EOF
  > #!/bin/sh
  > if [ "\$1" = "-config" ]; then
  >   exec cat "$PWD/msvc.config"
  > fi
  > exec "$actual_ocamlc" "\$@"
  > EOF
  $ chmod +x ocamlc-msvc windows-clang-cl
  $ cat > findlib.conf <<EOF
  > path=""
  > ocamlc="$PWD/ocamlc-msvc"
  > EOF
  $ unset OCAMLFIND_TOOLCHAIN
  $ export OCAMLFIND_CONF="$PWD/findlib.conf"

  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (foreign_stubs (language cxx) (names stub)))
  > EOF
  $ touch main.ml
  $ cat > stub.cpp <<'EOF'
  > #if !defined(_MSC_VER) || !defined(__clang__) || !defined(__cplusplus)
  > #error expected clang-cl in C++ mode
  > #endif
  > EOF
  $ dune build stub.obj

Check the compile argument and inspect the link command without running a
Windows linker.

  $ dune rules --format=json stub.obj main.exe > rules.json
  $ jq_dune 'rulesMatchingTarget("stub.obj") | ruleHasRunArg("/TP")' rules.json
  true
  $ jq_dune 'rulesMatchingTarget("main.exe") | ruleActionRunArgv
  >   | select(argListContainsSequence(["-o", "main.exe"]))
  >   | select(index("stub.obj")) | map(select(. == "-lc++" or . == "-lstdc++"))' rules.json
  []
