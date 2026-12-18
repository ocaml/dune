Test `dune fmt` with a running watch server.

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

  $ cat foo.ml
  let () = print_int (5 + 4)

  $ wait_for_watch_build_summary 1
  $ stop_dune
  File "foo.ml", line 1, characters 0-0:
  --- foo.ml
  +++ foo.ml.corrected
  @@ -1 +1 @@
  -let ()=print_int (5+4)
  +let () = print_int (5 + 4)
  Promoting _build/default/foo.ml.corrected to foo.ml.
  Had 1 error, waiting for filesystem changes...
