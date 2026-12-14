Testing `dune show targets` with absolute path arguments. Reproduces
#15103 (sub-issue of #12230).

  $ make_dune_project 3.25

  $ cat > dune <<EOF
  > (library
  >  (name simple))
  > EOF

  $ mkdir subdir
  $ cat > subdir/dune <<EOF
  > (library
  >  (name subdir_lib))
  > EOF

Relative paths from the workspace root work:

  $ dune show targets .
  dune
  dune-project
  simple.a
  simple.cma
  simple.cmxa
  simple.cmxs
  simple.ml-gen

An absolute path pointing at the same directory works identically to the
relative form:

  $ dune show targets $PWD
  dune
  dune-project
  simple.a
  simple.cma
  simple.cmxa
  simple.cmxs
  simple.ml-gen

The same call from a subdirectory also resolves. (--root is required
because INSIDE_DUNE disables workspace auto-detection.)

  $ (cd subdir && dune show targets --root .. $PWD)
  Entering directory '..'
  dune
  subdir_lib.a
  subdir_lib.cma
  subdir_lib.cmxa
  subdir_lib.cmxs
  subdir_lib.ml-gen
  Leaving directory '..'

Absolute paths to subdirectories of the workspace are accepted:

  $ dune show targets $PWD/subdir
  dune
  subdir_lib.a
  subdir_lib.cma
  subdir_lib.cmxa
  subdir_lib.cmxs
  subdir_lib.ml-gen

Absolute paths that are genuinely outside the workspace must continue to
fail with a clean error. This behaviour must not regress.

  $ dune show targets /tmp
  Error: Directories outside of the project are not supported: /tmp
  [1]

Absolute paths into the build directory are accepted too, and list the
same targets as the matching source directories:

  $ dune show targets $PWD/_build/default
  dune
  dune-project
  simple.a
  simple.cma
  simple.cmxa
  simple.cmxs
  simple.ml-gen

  $ dune show targets $PWD/_build/default/subdir
  dune
  subdir_lib.a
  subdir_lib.cma
  subdir_lib.cmxa
  subdir_lib.cmxs
  subdir_lib.ml-gen

An absolute path into the build directory of another context gets the
same error as the relative form:

  $ dune show targets _build/other
  Error: Directory _build/other is not in context "default".
  [1]

  $ dune show targets $PWD/_build/other
  Error: Directory _build/other is not in context "default".
  [1]
