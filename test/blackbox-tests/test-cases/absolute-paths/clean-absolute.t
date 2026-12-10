Testing `dune clean` with absolute path arguments (see #12230).

  $ make_dune_project 3.25
  $ echo '(lang dune 3.25)' > dune-workspace

  $ mkdir sub
  $ cat > sub/dune <<EOF
  > (rule
  >  (with-stdout-to target (echo "")))
  > EOF

A relative path works:

  $ dune build sub/target
  $ dune clean sub
  $ dune_cmd exists _build/default/sub/target
  false

An absolute path pointing at the same directory is rejected, as if it were
outside the workspace:

  $ dune build sub/target
  $ dune clean $PWD/sub
  Error:
  $TESTCASE_ROOT/sub
  is not inside the build directory or the source tree
  [1]
  $ dune_cmd exists _build/default/sub/target
  true

The same call from a subdirectory is silently ignored. (INSIDE_DUNE is unset
because it disables workspace auto-detection.)

  $ dune build sub/target
  $ (cd sub && unset INSIDE_DUNE && dune clean $PWD)
  $ dune_cmd exists _build/default/sub/target
  true

So is an absolute path into the build directory:

  $ dune build sub/target
  $ (unset INSIDE_DUNE && dune clean $PWD/_build/default/sub)
  $ dune_cmd exists _build/default/sub/target
  true

An absolute path outside the workspace is silently ignored too:

  $ (unset INSIDE_DUNE && dune clean /tmp)
