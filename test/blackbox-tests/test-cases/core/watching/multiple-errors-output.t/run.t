We test the output of the watch mode client when we have multiple errors

  $ start_dune

  $ dune rpc ping --wait
  Server appears to be responding normally

  $ dune build
  File "$TESTCASE_ROOT/libs/bar.ml", line 1, characters 8-20:
  1 | let y = "type error" + 3
              ^^^^^^^^^^^^
  This constant has type string but an expression was expected of type
    int
  File "$TESTCASE_ROOT/libs/baz.ml", line 1, characters 29-33:
  1 | let y = "unknown variable" ^ what
                                   ^^^^
  Unbound value what
  Error: Build failed with 2 errors.
  [1]

  $ wait_for_watch_build_summary 1
  $ stop_dune
  File "libs/bar.ml", line 1, characters 8-20:
  1 | let y = "type error" + 3
              ^^^^^^^^^^^^
  Error: This constant has type string but an expression was expected of type
           int
  File "libs/baz.ml", line 1, characters 29-33:
  1 | let y = "unknown variable" ^ what
                                   ^^^^
  Error: Unbound value what
  Had 2 errors, waiting for filesystem changes...

We also test forwarded `dune build` when a single compiler invocation emits
both a non-fatal warning and an error.

  $ mkdir warn_err
  $ cat > warn_err/dune <<'EOF'
  > (library (name warn_err))
  > EOF
  $ cat > warn_err/warn_err.ml <<'EOF'
  > module A : sig
  >   val f : unit
  >   [@@alert dep "deprecated"]
  > end = struct
  >   let f = ()
  > end
  > 
  > let () = A.f
  > let x : int = "oops"
  > EOF
  $ start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally
  $ dune build warn_err/warn_err.cma
  File "$TESTCASE_ROOT/warn_err/warn_err.ml", line 8, characters 9-12:
  8 | let () = A.f
               ^^^
  Warning: deprecated
  File "$TESTCASE_ROOT/warn_err/warn_err.ml", line 9, characters 14-20:
  9 | let x : int = "oops"
                    ^^^^^^
  This constant has type string but an expression was expected of type
    int
  Error: Build failed with 1 error and 1 warning.
  [1]
  $ stop_dune_quiet
