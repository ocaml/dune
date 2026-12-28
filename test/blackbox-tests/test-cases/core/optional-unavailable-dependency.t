Using an optional library whose dependencies are unavailable. The error names
the dependency that is unavailable. See #12544.

  $ make_dune_project 3.0
  $ mkdir lib
  $ cat > lib/dune << EOF
  > (library
  >  (name foo)
  >  (optional)
  >  (libraries doesnotexist))
  > EOF
  $ touch lib/foo.ml
  $ cat > dune << EOF
  > (executable
  >  (name main)
  >  (libraries foo))
  > EOF
  $ touch main.ml

  $ dune build ./main.exe
  File "dune", line 3, characters 12-15:
  3 |  (libraries foo))
                  ^^^
  Error: Library "foo" in _build/default/lib is hidden (optional with
  unavailable dependencies).
  lib/dune:4: Library "doesnotexist" not found.
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]

A missing ppx runtime dependency:

  $ cat > lib/dune << EOF
  > (library
  >  (name foo)
  >  (optional)
  >  (ppx_runtime_libraries doesnotexist))
  > EOF

  $ dune build ./main.exe
  File "dune", line 3, characters 12-15:
  3 |  (libraries foo))
                  ^^^
  Error: Library "foo" in _build/default/lib is hidden (optional with
  unavailable dependencies).
  lib/dune:4: Library "doesnotexist" not found.
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
