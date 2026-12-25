Bytecode executables linked with -output-complete-obj, such as
(byte object) and (byte shared_object), include their foreign stubs.

See #7800.

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF

  $ cat > dune <<EOF
  > (executable
  >  (name main)
  >  (modes (byte object) (byte shared_object))
  >  (foreign_stubs (language c) (names stub)))
  > (rule
  >  (targets static.exe)
  >  (deps main.bc%{ext_obj} static.c)
  >  (action
  >   (run %{cc} -o %{targets} -I %{ocaml_where} %{deps}
  >    %{ocaml-config:bytecomp_c_libraries})))
  > EOF

  $ cat > stub.c <<EOF
  > #include <stdio.h>
  > #include <caml/mlvalues.h>
  > value hello(value unit) {
  >   printf("hello from C\n");
  >   fflush(stdout);
  >   return Val_unit;
  > }
  > EOF

  $ cat > main.ml <<EOF
  > external hello : unit -> unit = "hello"
  > let () = hello ()
  > EOF

  $ cat > static.c <<EOF
  > #include <caml/callback.h>
  > int main(int argc, char **argv) {
  >   caml_startup(argv);
  >   return 0;
  > }
  > EOF

  $ dune build ./static.exe && ./_build/default/static.exe
  File "dune", lines 1-4, characters 0-112:
  1 | (executable
  2 |  (name main)
  3 |  (modes (byte object) (byte shared_object))
  4 |  (foreign_stubs (language c) (names stub)))
  Error: Pure bytecode executables cannot contain foreign stubs.
  Hint: If you only need to build a native executable use "(modes exe)".
  Hint: To build a bytecode executable with foreign stubs, put the stubs in a
  library and depend on that library.
  [1]
  $ dune build ./main.bc.so
  File "dune", lines 1-4, characters 0-112:
  1 | (executable
  2 |  (name main)
  3 |  (modes (byte object) (byte shared_object))
  4 |  (foreign_stubs (language c) (names stub)))
  Error: Pure bytecode executables cannot contain foreign stubs.
  Hint: If you only need to build a native executable use "(modes exe)".
  Hint: To build a bytecode executable with foreign stubs, put the stubs in a
  library and depend on that library.
  [1]
