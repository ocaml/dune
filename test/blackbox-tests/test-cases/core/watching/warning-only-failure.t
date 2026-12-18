A failing command that starts with a compiler warning must not drop its failure
output or cause a forwarded build to exit 0.

  $ echo '(lang dune 3.20)' > dune-project
  $ echo 'let x = 1' > foo.ml
  $ cat > dune << 'EOF'
  > (rule
  >  (alias fail)
  >  (deps foo.ml)
  >  (action
  >   (bash "echo 'File \"foo.ml\", line 1, characters 4-5:'; echo 'Warning 26 [unused-var]: unused variable x.'; echo 'Fatal error: boom'; exit 1")))
  > EOF

  $ start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

  $ dune build @fail
  File "$TESTCASE_ROOT/foo.ml", line 1, characters 4-5:
  1 | let x = 1
          ^
  Warning: unused variable x.
  Fatal error: boom
  Warning: Build completed with 1 warning.
  $ wait_for_watch_build_summary 1
  $ stop_dune
  File "foo.ml", line 1, characters 4-5:
  Warning 26 [unused-var]: unused variable x.
  Fatal error: boom
  Had 1 error, waiting for filesystem changes...
