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

An absolute path pointing at the same directory works identically to the
relative form:

  $ dune build sub/target
  $ dune clean $PWD/sub
  $ dune_cmd exists _build/default/sub/target
  false

The same call from a subdirectory also resolves. (INSIDE_DUNE is unset because
it disables workspace auto-detection.)

  $ dune build sub/target
  $ (cd sub && unset INSIDE_DUNE && dune clean $PWD)
  $ dune_cmd exists _build/default/sub/target
  false

So does an absolute path into the build directory:

  $ dune build sub/target
  $ (unset INSIDE_DUNE && dune clean $PWD/_build/default/sub)
  $ dune_cmd exists _build/default/sub/target
  false

An absolute path outside the workspace is an error:

  $ (unset INSIDE_DUNE && dune clean /tmp)
  Error: /tmp is not inside the build directory or the source tree
  [1]
