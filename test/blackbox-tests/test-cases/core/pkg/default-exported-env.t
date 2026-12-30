Some environment variables are automatically exported by packages:

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > EOF
  $ make_lockpkg usetest <<'EOF'
  > (version 0.0.1)
  > (depends test)
  > (build
  >  (system "\| echo MANPATH=$MANPATH
  >          "\| echo OCAMLPATH=$OCAMLPATH
  >          "\| echo CAML_LD_LIBRARY_PATH=$CAML_LD_LIBRARY_PATH
  >          "\| echo OCAMLTOP_INCLUDE_PATH=$OCAMLTOP_INCLUDE_PATH
  >          "\| echo PATH=$PATH
  >  ))
  > EOF

  $ mkdir .bin
  $ ln -s $(which ocamlc) .bin/ocamlc
  $ ln -s $(which sh) .bin/sh
  $ dune=$(which dune)
  $ MANPATH="" OCAMLPATH="" CAML_LD_LIBRARY_PATH="" OCAMLTOP_INCLUDE_PATH="" PATH="$PWD/.bin" build_pkg usetest 2>&1 | censor | dune_cmd subst 'dune_[0-9a-f]+_self-in-path' 'dune_SELF_IN_PATH'
  MANPATH=$PWD/_build/_private/default/.packages/$DIGEST/man
  OCAMLPATH=$PWD/_build/_private/default/.packages/$DIGEST/lib
  CAML_LD_LIBRARY_PATH=$PWD/_build/_private/default/.packages/$DIGEST/lib/stublibs
  OCAMLTOP_INCLUDE_PATH=$PWD/_build/_private/default/.packages/$DIGEST/lib/toplevel
  PATH=$TMPDIR/dune_SELF_IN_PATH:$PWD/_build/_private/default/.packages/$DIGEST/bin:$PWD/.bin
