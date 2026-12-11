Generating the link rule for an empty C++ stub must not require C++ standard
headers. Put -nostdinc in the compiler wrapper so it also applies to probes
that run without the project's flags.

  $ cat > clang-no-headers <<'EOF'
  > #!/bin/sh
  > unset CPATH CPLUS_INCLUDE_PATH
  > exec clang -Qunused-arguments -nostdinc "$@"
  > EOF
  $ chmod +x clang-no-headers
  $ export PATH="$PWD:$PATH"
  $ ./clang-no-headers -x c++ -fsyntax-only - <<'EOF'
  > #if __has_include(<cstddef>)
  > #error unexpected system C++ headers
  > #endif
  > EOF

  $ cat > ocamlc-clang <<EOF
  > #!/bin/sh
  > if [ "\$1" = -config ]; then
  >   ocamlc -config | sed -e 's/^c_compiler:.*/c_compiler: clang-no-headers/' \
  >     -e 's/^ocamlc_cflags:.*/ocamlc_cflags:/'
  > else
  >   exec ocamlc "\$@"
  > fi
  > EOF
  $ chmod +x ocamlc-clang
  $ cat > findlib.conf <<EOF
  > path=""
  > ocamlc="$PWD/ocamlc-clang"
  > EOF
  $ unset OCAMLFIND_TOOLCHAIN
  $ export OCAMLFIND_CONF="$PWD/findlib.conf"

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (foreign_stubs (language cxx) (names stub)))
  > EOF
  $ touch main.ml stub.cpp
  $ dune build stub.o
  $ dune rules main.exe > /dev/null
