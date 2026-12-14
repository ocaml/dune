Testing `dune show aliases` with absolute path arguments. Reproduces
#15103 (sub-issue of #12230).

  $ make_dune_project 3.25

  $ cat > dune <<EOF
  > (alias
  >  (name foo))
  > EOF

  $ mkdir subdir
  $ cat > subdir/dune <<EOF
  > (alias
  >  (name bar))
  > EOF

Relative paths from the workspace root work. We filter to the
user-defined aliases so the test is not brittle to dune adding new
auto-generated aliases:

  $ dune show aliases . 2>&1 | grep -E '^(foo|bar)$'
  foo

An absolute path pointing at the same directory works identically to the
relative form:

  $ dune show aliases $PWD 2>&1 | grep -E '^(foo|bar)$'
  foo

The same call from a subdirectory also resolves. (--root is required
because INSIDE_DUNE disables workspace auto-detection.)

  $ (cd subdir && dune show aliases --root .. $PWD) 2>&1 | grep -E '^(foo|bar)$'
  bar

Absolute paths to subdirectories of the workspace are accepted:

  $ dune show aliases $PWD/subdir 2>&1 | grep -E '^(foo|bar)$'
  bar

Absolute paths that are genuinely outside the workspace must continue to
fail with a clean error. This behaviour must not regress.

  $ dune show aliases /tmp
  Error: Directories outside of the project are not supported: /tmp
  [1]

Absolute paths into the build directory are accepted too:

  $ dune show aliases $PWD/_build/default 2>&1 | grep -E '^(foo|bar)$'
  foo

  $ dune show aliases $PWD/_build/default/subdir 2>&1 | grep -E '^(foo|bar)$'
  bar
