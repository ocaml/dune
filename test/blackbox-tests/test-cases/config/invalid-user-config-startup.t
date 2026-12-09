An invalid user config file must not crash Dune before command-line flags like
`--version` or `--no-config` are parsed, and `dune build` should report a clean
formatted error rather than an uncaught startup exception.

  $ make_dune_project 3.25
  $ mkdir -p xdg/dune
  $ cat > xdg/dune/config <<EOF
  > (lang dune 3.25)
  > (bogus_field foo)
  > EOF

  $ run_dune() {
  >   (
  >     unset INSIDE_DUNE
  >     setup_xdg_runtime_dir
  >     out=$(XDG_CONFIG_HOME="$PWD/xdg" dune "$@" 2>&1)
  >     status=$?
  >     printf '%s\n' "$out" | grep -v -E 'Raised at|Called from'
  >     exit $status
  >   )
  > }

  $ run_dune --version
  dune: internal error, uncaught exception:
        File
        "$TESTCASE_ROOT/xdg/dune/config",
        line 2, characters 1-12:
        Error: Unknown field "bogus_field"
        
  Fatal error: exception ("Unexpected result evaluating term with no args", { error = "exn" })
  [2]

  $ run_dune build --root . --no-config
  dune: internal error, uncaught exception:
        File
        "$TESTCASE_ROOT/xdg/dune/config",
        line 2, characters 1-12:
        Error: Unknown field "bogus_field"
        
  Fatal error: exception ("Unexpected result evaluating term with no args", { error = "exn" })
  [2]

  $ run_dune build --root .
  dune: internal error, uncaught exception:
        File
        "$TESTCASE_ROOT/xdg/dune/config",
        line 2, characters 1-12:
        Error: Unknown field "bogus_field"
        
  Fatal error: exception ("Unexpected result evaluating term with no args", { error = "exn" })
  [2]
