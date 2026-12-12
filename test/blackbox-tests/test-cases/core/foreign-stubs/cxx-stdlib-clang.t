Clang does not always use libc++: on most Linux distributions it compiles C++
against libstdc++. C++ stubs must be linked against the library that Clang
uses (#17365).

Use a mock compiler that identifies itself as Clang. It reports libc++ when
passed -stdlib=libc++, the library named in $CPLUS_INCLUDE_PATH/stdlib when that
variable is set, and the library written in cxx-stdlib otherwise.

  $ make_dune_project 3.26
  $ actual_ocamlc=$(command -v ocamlc)
  $ cat > ocamlc-clang <<EOF
  > #!/bin/sh
  > if [ "\$1" = "-config" ]; then
  >   "$actual_ocamlc" -config | sed \
  >     -e 's/^ccomp_type:.*/ccomp_type: cc/' \
  >     -e "s|^c_compiler:.*|c_compiler: $PWD/mock-clang \$MOCK_CLANG_FLAGS|"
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
  >   case " \$* " in
  >     *" -stdlib=libc++ "*) echo libc++ ;;
  >     *) if [ -n "\$CPLUS_INCLUDE_PATH" ]; then
  >          cat "\$CPLUS_INCLUDE_PATH/stdlib"
  >        else
  >          cat "$PWD/cxx-stdlib"
  >        fi ;;
  >   esac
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

The flags of the configured C compiler are passed to the probe, so
-stdlib=libc++ selects libc++ even when Clang uses libstdc++ by default:

  $ echo libstdc++ > cxx-stdlib
  $ dune clean
  $ link_flags
  -cclib -lstdc++
  $ MOCK_CLANG_FLAGS=-stdlib=libc++ link_flags
  -cclib -lc++

Changing CPLUS_INCLUDE_PATH runs the probe again, without cleaning the build:

  $ mkdir libstdcxx-headers libcxx-headers
  $ echo libstdc++ > libstdcxx-headers/stdlib
  $ echo libc++ > libcxx-headers/stdlib
  $ CPLUS_INCLUDE_PATH=$PWD/libstdcxx-headers link_flags
  -cclib -lstdc++
  $ CPLUS_INCLUDE_PATH=$PWD/libcxx-headers link_flags
  -cclib -lc++
