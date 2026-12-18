Build a library with ctypes stubs when ocamlopt is not available, for example
on platforms where OCaml only has a bytecode compiler.
See #13650.

Hide ocamlopt by putting a directory with every tool but ocamlopt first in the
PATH. Dune looks for ocamlopt next to ocamlc, so it does not find it there.

  $ mkdir .bin
  $ for tool in ocaml ocamlc ocamldep ocamlmklib ocamlobjinfo; do
  >   ln -s "$(command -v $tool)" .bin/$tool
  > done
  $ export PATH=$PWD/.bin:$PATH

  $ cat > dune-project << EOF
  > (lang dune 3.7)
  > (using ctypes 0.3)
  > EOF

  $ cat > dune << EOF
  > (library
  >  (name l)
  >  (ctypes
  >   (external_library_name none)
  >   (build_flags_resolver vendored)
  >   (type_description
  >    (functor bindings)
  >    (instance types))
  >   (generated_entry_point c)))
  > EOF

  $ cat > bindings.ml << EOF
  > module Types(F:Ctypes.TYPE) = struct end
  > EOF

  $ dune build
