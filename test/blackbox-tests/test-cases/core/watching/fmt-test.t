  $ echo '(lang dune 3.20)' > dune-project
  $ cat > dune << EOF
  > (executable
  >  (name foo))
  > EOF

  $ touch .ocamlformat

  $ echo "let ()=print_int (5+4)" > foo.ml

  $ start_dune

  $ dune rpc ping --wait
  Server appears to be responding normally

  $ dune fmt

Remove the fake ocamlformat from the dune file to see the real output
  $ cat foo.ml
  (* fake ocamlformat output *)

  $ wait_for_watch_build_summary 1
  $ stop_dune
  fake ocamlformat is running: "--impl" "./foo.ml"
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let ()=print_int (5+4)
  +(* fake ocamlformat output *)
  \ No newline at end of file
  Promoting _build/default/foo.ml.corrected to foo.ml.
  Had 1 error, waiting for filesystem changes...
