Forwarded builds and `dune diagnostics` should display related diagnostics.

  $ echo '(lang dune 3.20)' > dune-project
  $ echo '(library (name foo))' > dune
  $ echo 'val x : int' > foo.mli
  $ echo 'let x = true' > foo.ml

  $ start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

  $ dune build
  File "$TESTCASE_ROOT/foo.ml", line 1, characters 0-0:
  The implementation foo.ml does not match the interface foo.mli: 
  Values do not match: val x : bool is not included in val x : int
  The type bool is not compatible with the type int
  File "$TESTCASE_ROOT/foo.mli", line 1, characters 0-11:
  1 | val x : int
      ^^^^^^^^^^^
  Expected declaration
  File "$TESTCASE_ROOT/foo.ml", line 1, characters 4-5:
  1 | let x = true
          ^
  Actual declaration
  Error: Build failed with 1 error.
  [1]
  $ dune diagnostics
  File "$TESTCASE_ROOT/foo.ml", line 1, characters 0-0:
  The implementation foo.ml does not match the interface foo.mli: 
  Values do not match: val x : bool is not included in val x : int
  The type bool is not compatible with the type int
  File "$TESTCASE_ROOT/foo.mli", line 1, characters 0-11:
  1 | val x : int
      ^^^^^^^^^^^
  Expected declaration
  File "$TESTCASE_ROOT/foo.ml", line 1, characters 4-5:
  1 | let x = true
          ^
  Actual declaration
  $ wait_for_watch_build_summary 1
  $ stop_dune
  File "foo.ml", line 1:
  Error: The implementation foo.ml does not match the interface foo.mli: 
         Values do not match: val x : bool is not included in val x : int
         The type bool is not compatible with the type int
         File "foo.mli", line 1, characters 0-11: Expected declaration
         File "foo.ml", line 1, characters 4-5: Actual declaration
  Had 1 error, waiting for filesystem changes...
