The default implementation of a depends on another virtual library b.

  $ make_dune_project 3.26
  $ mkdir a a_default b b_default b_alt
  $ virtual_lib() {
  >   echo 'val value : string' > "$1/$1.mli"
  >   cat > "$1/dune" <<EOF
  > (library
  >  (name $1)
  >  (virtual_modules $1)
  >  (default_implementation $2))
  > EOF
  > }
  $ virtual_lib a a_default
  $ virtual_lib b b_default

  $ echo '(library (name b_default) (implements b))' > b_default/dune
  $ echo 'let value = "default"' > b_default/b.ml
  $ echo '(library (name b_alt) (implements b))' > b_alt/dune
  $ echo 'let value = "alternate"' > b_alt/b.ml

  $ use_b() {
  >   cat > a_default/dune <<EOF
  > (library
  >  (name a_default)
  >  (implements a)
  >  (libraries $1))
  > EOF
  > }
  $ echo 'let value = B.value' > a_default/a.ml
  $ echo 'let () = print_endline A.value' > main.ml
  $ run() {
  >   echo "(executable (name main) (libraries $*))" > dune
  >   dune exec ./main.exe
  > }

The executable can leave the choice of b to Dune or select b_alt explicitly.

  $ use_b b
  $ run a
  default
  $ run a b_alt
  alternate

The default implementation of a can itself select b_alt.

  $ use_b b_alt
  $ run a
  alternate

CR: Listing both virtual libraries should preserve that choice. Instead Dune
also selects b_default and reports the same conflict in either order.

  $ run a b > a-b.log 2>&1
  [1]
  $ run b a > b-a.log 2>&1
  [1]
  $ diff a-b.log b-a.log
  $ cat a-b.log
  Error: Conflicting implementations for virtual library "b" in
  _build/default/b:
  - "b_default" in _build/default/b_default
  - "b_alt" in _build/default/b_alt
    -> required by library "a_default" in _build/default/a_default via default
       implementation for library "a" in _build/default/a
  This cannot work.
  -> required by executable main in dune:1
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe

An implementation of b cannot serve as the default for a.

  $ virtual_lib a b_alt
  $ dune build main.exe
  Error: "b_alt" is not an implementation of "a".
  -> required by executable main in dune:1
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
