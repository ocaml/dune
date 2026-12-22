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

An absolute path pointing at the same file works identically to the
relative form:

  $ dune describe pp $PWD/foo.ml
  let () = print_endline "preprocessed"

So does an absolute path to a file in a subdirectory:

  $ dune describe pp $PWD/sub/bar.ml
  let () = print_endline "preprocessed"

A doubled separator after the workspace root makes no difference:

  $ dune describe pp $PWD//foo.ml
  let () = print_endline "preprocessed"

A relative path given from a subdirectory is resolved from that
subdirectory, like `dune ocaml top-module` does:

  $ (cd sub &&
  >  unset INSIDE_DUNE &&
  >  dune describe pp bar.ml)
  let () = print_endline "preprocessed"

An absolute path that is genuinely outside the workspace produces a clean
user error rather than a crash:

  $ dune describe pp /tmp/does-not-exist.ml
  Error: Path is not a descendant of the workspace root.
  [1]

From outside an explicit workspace, relative and absolute paths must both
resolve inside the root selected by --root:

  $ (cd sub && make_dune_project 3.25)
  $ dune describe pp --no-print-directory --root sub bar.ml
  let () = print_endline "preprocessed"
  $ dune describe pp --no-print-directory --root sub "$PWD/sub/bar.ml"
  let () = print_endline "preprocessed"
  $ dune describe pp --no-print-directory --root sub "$PWD/foo.ml"
  Error: Path is not a descendant of the workspace root.
  [1]
