Clang does not always use libc++: on most Linux distributions it compiles C++
against libstdc++. C++ stubs must be linked against the library that Clang
uses (#17365).

Use a mock compiler that identifies itself as Clang and reports the C++
standard library written in cxx-stdlib unless -stdlib=libc++ overrides it.

  $ make_dune_project 3.26
  $ actual_ocamlc=$(command -v ocamlc)
  $ export MOCK_CLANG_FLAGS=
  $ cat > ocamlc-clang <<EOF
  > #!/bin/sh
  > if [ "\$1" = "-config" ]; then
  >   "$actual_ocamlc" -config | sed \
  >     -e 's/^ccomp_type:.*/ccomp_type: cc/' \
  >     -e 's/^ext_obj:.*/ext_obj: .o/' \
  >     -e "s|^c_compiler:.*|c_compiler: mock-clang \$MOCK_CLANG_FLAGS|"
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
  > case " \$* " in
  >   *' -x '*)
  >     case " \$* " in
  >       *' -stdlib=libc++ '*) echo libc++ ;;
  >       *) cat "$PWD/cxx-stdlib" ;;
  >     esac ;;
  >   *) echo clang ;;
  > esac
  > EOF
  $ chmod +x ocamlc-clang mock-clang
  $ export PATH="$PWD:$PATH"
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
  -cclib -lc++

Clang using libc++:

  $ echo libc++ > cxx-stdlib
  $ dune clean
  $ link_flags
  -cclib -lc++

Clang defaults to libstdc++, but OCaml's configured compiler command selects
libc++. Both the stub compilation and the link rule must honor that choice:

  $ echo libstdc++ > cxx-stdlib
  $ export MOCK_CLANG_FLAGS=-stdlib=libc++
  $ export DUNE_BUILD_DIR=_build-flagged
  $ dune rules --format=json stub.o main.exe > rules.json
  $ jq_dune 'rulesMatchingTarget("stub.o") | ruleHasRunArg("-stdlib=libc++")' rules.json
  true
  $ jq_dune 'rulesMatchingTarget("main.exe")
  >   | ruleHasRunContaining(["-cclib", "-lc++"])' rules.json
  true
