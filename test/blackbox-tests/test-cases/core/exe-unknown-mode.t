Unknown link modes in an executable's modes field. See #5081.

  $ make_dune_project 3.20
  $ touch main.ml

  $ cat > dune <<EOF
  > (executable (name main) (modes foo))
  > EOF
  $ dune build ./main.exe
  File "dune", line 1, characters 31-34:
  1 | (executable (name main) (modes foo))
                                     ^^^
  Error: Unknown value foo
  [1]

The shorthand c does not exist, (byte c) has to be used:

  $ cat > dune <<EOF
  > (executable (name main) (modes c))
  > EOF
  $ dune build ./main.exe
  File "dune", line 1, characters 31-32:
  1 | (executable (name main) (modes c))
                                     ^
  Error: Unknown value c
  Hint: use (byte c) to embed bytecode in a C file
  [1]

An unknown binary kind:

  $ cat > dune <<EOF
  > (executable (name main) (modes (byte foo)))
  > EOF
  $ dune build ./main.exe
  File "dune", line 1, characters 37-40:
  1 | (executable (name main) (modes (byte foo)))
                                           ^^^
  Error: Unknown constructor foo
  [1]
