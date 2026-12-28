Dune passes the standard C flags when it compiles the program that generates
the ctypes types. If the vendored c_flags also contain :standard, the standard
flags are still passed only once to that program. See #6481.

  $ cp ../example-bindings/function_description.ml \
  >   ../example-bindings/type_description.ml stubgen/
  $ LIBEX=$(realpath "$PWD/../libexample")
  $ TARGET=./stubgen/vendor
  $ mkdir -p $TARGET && install $LIBEX/*example* $TARGET
  $ DYLD_LIBRARY_PATH="$TARGET" LD_LIBRARY_PATH="$TARGET" dune exec ./example.exe
  4

Count how many times the marker from the standard flags is passed to the
compiler:

  $ dune trace cat | jq_dune -c '
  >   processes
  >   | select(.args.target_files // [] | any(test("__c_cout_generated_(types\\.exe|functions__.*\\.o)$")))
  >   | { target: (.args.target_files[0] | split("/") | last)
  >     , markers: [.args.process_args[] | select(. == "-DSTANDARD_MARKER")] | length
  >     }'
  {"target":"examplelib__c_cout_generated_types.exe","markers":1}
  {"target":"examplelib__c_cout_generated_functions__Function_description__Functions.o","markers":1}
