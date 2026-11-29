Testing `dune describe pp` with absolute path arguments. Reproduces #15093
(sub-issue of #12230). The fixture uses a real preprocessor (sed
substitution) so the test exercises the pp pipeline, which is what
`dune describe pp` is meant to inspect.

  $ make_dune_project 3.25
  $ echo '(lang dune 3.25)' > dune-workspace

  $ cat > dune <<EOF
  > (executable
  >  (name foo)
  >  (preprocess (action (run sed -e s/REPLACE/preprocessed/ %{input-file}))))
  > EOF

  $ cat > foo.ml <<EOF
  > let () = print_endline "REPLACE"
  > EOF

  $ mkdir sub
  $ cat > sub/dune <<EOF
  > (executable
  >  (name bar)
  >  (preprocess (action (run sed -e s/REPLACE/preprocessed/ %{input-file}))))
  > EOF
  $ cat > sub/bar.ml <<EOF
  > let () = print_endline "REPLACE"
  > EOF

A relative path works:

  $ dune describe pp foo.ml
  let () = print_endline "preprocessed"

CR-someday: an absolute path pointing at the same file should work
identically to the relative form. Today it crashes with a Code_error.

  $ dune describe pp $PWD/foo.ml 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]

CR-someday: an absolute path to a file in a subdirectory should work too.

  $ dune describe pp $PWD/sub/bar.ml 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]

CR-someday: a relative path given from a subdirectory should be resolved
from that subdirectory, like `dune ocaml top-module` does. Today it is
resolved from the workspace root.

  $ (cd sub &&
  >  unset INSIDE_DUNE &&
  >  dune describe pp bar.ml)
  Entering directory '$TESTCASE_ROOT'
  Error: _build/default/bar.ml does not exist
  Leaving directory '$TESTCASE_ROOT'
  [1]

An absolute path that is genuinely outside the workspace should produce a
clean user error rather than a crash.

  $ dune describe pp /tmp/does-not-exist.ml 2>&1 | grep "Internal error"
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  [1]
