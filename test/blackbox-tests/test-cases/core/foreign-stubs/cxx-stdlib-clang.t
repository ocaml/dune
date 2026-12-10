Clang does not always use libc++: on most Linux distributions it compiles C++
against libstdc++. C++ stubs must be linked against the library that Clang
uses (#17365).

Use a mock compiler that identifies itself as Clang and reports the C++
standard library written in cxx-stdlib.

  $ make_dune_project 3.26
  $ actual_ocamlc=$(command -v ocamlc)
  $ cat > ocamlc-clang <<EOF
  > #!/bin/sh
  > if [ "\$1" = "-config" ]; then
  >   "$actual_ocamlc" -config | sed \
  >     -e 's/^ccomp_type:.*/ccomp_type: cc/' \
  >     -e 's|^c_compiler:.*|c_compiler: $PWD/mock-clang|'
  > else
  >   exec "$actual_ocamlc" "\$@"
  > fi
  > EOF
  $ cat > findlib.conf <<EOF
  > path=""
  > ocamlc="$PWD/ocamlc-clang"
  > EOF
  $ cat > mock-clang <<EOF
  > #!/bin/sh
  > if [ "\$1" = "-x" ]; then
  >   cat "$PWD/cxx-stdlib"
  > else
  >   echo clang
  > fi
  > EOF
  $ chmod +x ocamlc-clang mock-clang
  $ unset OCAMLFIND_TOOLCHAIN
  $ export OCAMLFIND_CONF="$PWD/findlib.conf"

  $ cat > dune <<EOF
  > (executable
  >  (name main)
  >  (foreign_stubs (language cxx) (names stub)))
  > EOF
  $ touch main.ml stub.cpp

  $ link_flags () { dune rules main.exe | tr -s '\n' ' ' | grep -o -e '-cclib -l[a-z+]*'; }

Clang using libstdc++:

  $ echo libstdc++ > cxx-stdlib
  $ link_flags
  -cclib -lstdc++

Clang using libc++:

  $ echo libc++ > cxx-stdlib
  $ dune clean
  $ link_flags
  -cclib -lc++
