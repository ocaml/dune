Test that (deps (package ...)) in a cram stanza sets up all layout env vars.

  $ make_mypkg_stubs_project

Capture baselines into a setup script for the inner test:

  $ mkdir tests
  $ cat >tests/setup.sh <<EOF
  > $(declare -f env_added)
  > BASELINE_PATH='$PATH'
  > BASELINE_OCAMLPATH='$OCAMLPATH'
  > BASELINE_CAML_LD_LIBRARY_PATH='$CAML_LD_LIBRARY_PATH'
  > BASELINE_OCAMLFIND_IGNORE_DUPS_IN='$OCAMLFIND_IGNORE_DUPS_IN'
  > BASELINE_OCAMLTOP_INCLUDE_PATH='$OCAMLTOP_INCLUDE_PATH'
  > BASELINE_MANPATH='$MANPATH'
  > EOF
  $ cat >tests/dune <<EOF
  > (cram
  >  (shell bash)
  >  (deps (package mypkg))
  >  (setup_scripts setup.sh))
  > EOF
  $ cat >tests/check-env.t <<'EOF'
  >   $ env_added "$PATH" "$BASELINE_PATH"
  >   $ env_added "$OCAMLPATH" "$BASELINE_OCAMLPATH"
  >   $ env_added "$CAML_LD_LIBRARY_PATH" "$BASELINE_CAML_LD_LIBRARY_PATH"
  >   $ env_added "$OCAMLFIND_IGNORE_DUPS_IN" "$BASELINE_OCAMLFIND_IGNORE_DUPS_IN"
  >   $ env_added "$OCAMLTOP_INCLUDE_PATH" "$BASELINE_OCAMLTOP_INCLUDE_PATH"
  >   $ env_added "$MANPATH" "$BASELINE_MANPATH"
  > EOF

The inner test fails showing exactly what the package dep added to each var:

  $ dune runtest tests 2>&1 | censor
  File "tests/check-env.t", line 1, characters 0-0:
  --- tests/check-env.t
  +++ tests/check-env.t.corrected
  @@ -1,6 +1,12 @@
     $ env_added "$PATH" "$BASELINE_PATH"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/bin
     $ env_added "$OCAMLPATH" "$BASELINE_OCAMLPATH"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/lib
     $ env_added "$CAML_LD_LIBRARY_PATH" "$BASELINE_CAML_LD_LIBRARY_PATH"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/lib/stublibs
     $ env_added "$OCAMLFIND_IGNORE_DUPS_IN" "$BASELINE_OCAMLFIND_IGNORE_DUPS_IN"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/lib
     $ env_added "$OCAMLTOP_INCLUDE_PATH" "$BASELINE_OCAMLTOP_INCLUDE_PATH"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/lib/toplevel
     $ env_added "$MANPATH" "$BASELINE_MANPATH"
  +  $TESTCASE_ROOT/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/man
  [1]
