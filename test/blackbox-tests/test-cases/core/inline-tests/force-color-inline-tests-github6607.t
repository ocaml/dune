This shows that the test suite is impacted by FORCE_COLOR=1 (#6607).
This environment variable should only impact the output of dune, not behavior
visible from within the test suite.

  $ make_dune_project 1.0

  $ cat > dune << EOF
  > (library
  >  (name l)
  >  (libraries stdune)
  >  (preprocess (pps ppx_expect))
  >  (inline_tests))
  > EOF

  $ cat > l.ml << EOF
  > open[@ocaml.alert "-unstable"] Stdune
  > 
  > let%expect_test _ =
  >   User_message.print (User_error.make []);
  >   [%expect]
  > EOF

When running without `FORCE_COLOR`, no escape codes are present in the output
string. But when it is set to `1`, escape codes are present.
Remarks:
- it is necessary to pipe into `tr` to see the difference because otherwise these
escape codes are stripped by cram, and it is necessary
- it is necessary to call `dune clean` because `dune` does not know that the
runtest depends on `FORCE_COLOR`.

The expected outcome would be that both of these runs output the same corrected
file.

  $ dune runtest --auto-promote
  File "l.ml", line 1, characters 0-0:
  --- l.ml
  +++ l.ml.corrected
  @@ -2,4 +2,4 @@
   
   let%expect_test _ =
     User_message.print (User_error.make []);
  -  [%expect]
  +  [%expect {| Error: |}]
  Promoting _build/default/l.ml.corrected to l.ml.
  [1]
  $ < l.ml tr '\033' '?'
  open[@ocaml.alert "-unstable"] Stdune
  
  let%expect_test _ =
    User_message.print (User_error.make []);
    [%expect {| Error: |}]
  $ dune clean
  $ FORCE_COLOR=1 dune runtest --auto-promote
  File "l.ml", line 1, characters 0-0:
  --- l.ml
  +++ l.ml.corrected
  @@ -2,4 +2,4 @@
   
   let%expect_test _ =
     User_message.print (User_error.make []);
  -  [%expect {| Error: |}]
  +  [%expect {| Error: |}]
  Promoting _build/default/l.ml.corrected to l.ml.
  [1]
  $ < l.ml tr '\033' '?'
  open[@ocaml.alert "-unstable"] Stdune
  
  let%expect_test _ =
    User_message.print (User_error.make []);
    [%expect {| ?[1;31mError?[0m: |}]
