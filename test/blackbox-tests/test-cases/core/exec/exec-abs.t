Testing interaction of dune exec and absolute directories.

  $ make_dune_project 3.20

  $ cat > dune <<EOF
  > (executable
  >  (name foo))
  > EOF

  $ cat > foo.ml <<EOF
  > let () = print_endline "hi" ;;
  > EOF

  $ dune exec ./foo.exe
  hi

Dune exec is able to handle absolute executable paths.

  $ dune exec $PWD/foo.exe
  hi

Lets check some validation:

  $ dune exec ..
  Error: Program '..' not found!
  [1]
  $ dune exec .
  Error: Program '.' not found!
  [1]
  $ dune exec /.
  Error: Program '/.' not found!
  [1]
  $ dune exec /
  Error: Program '/' not found!
  [1]

A program outside the workspace runs too, but not when its path starts with the
workspace root and leaves it through "..":

  $ cp _build/default/foo.exe outside.exe
  $ outside=$PWD/outside.exe
  $ mkdir ws
  $ echo '(lang dune 3.20)' > ws/dune-project
  $ cd ws
  $ dune exec $outside
  hi
  $ dune exec $PWD/../outside.exe
  Error: path outside the workspace: ../outside.exe from .
  [1]
