Runs bytecode-only PPX rewriters when preprocessing executables.

  $ make_dune_project 3.12

  $ mkdir bin
  $ cat > bin/dune << EOF
  > (executable
  >  (name e)
  >  (preprocess (pps fooppx)))
  > EOF
  $ cat >bin/e.ml <<EOF
  > print_endline "Hello World"
  > EOF

  $ dune exec -- bin/e.exe
  running rewriter
  Hello World
