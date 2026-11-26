The (dir) of a package must be inside the project that declares the package.
This only matters for nested projects: at the workspace root, such a path is
already rejected for being outside the workspace.

  $ make_dune_project 3.25
  $ mkdir sub
  $ build_with_dir() {
  >   cat > sub/dune-project <<EOF
  > (lang dune 3.25)
  > (package (name p) (dir $1) (allow_empty))
  > EOF
  >   dune build
  > }

Paths that stay inside the project are accepted:

  $ build_with_dir .
  $ build_with_dir a/../b

Paths that leave the project are rejected:

  $ build_with_dir ..
  File "sub/dune-project", line 2, characters 23-25:
  2 | (package (name p) (dir ..) (allow_empty))
                             ^^
  Error: Directory "." is outside the project rooted at "sub".
  The directory of a package must be inside its project.
  [1]
  $ build_with_dir ../other
  File "sub/dune-project", line 2, characters 23-31:
  2 | (package (name p) (dir ../other) (allow_empty))
                             ^^^^^^^^
  Error: Directory "other" is outside the project rooted at "sub".
  The directory of a package must be inside its project.
  [1]

A sibling directory sharing a prefix with the project is still outside it:

  $ build_with_dir ../sub2
  File "sub/dune-project", line 2, characters 23-30:
  2 | (package (name p) (dir ../sub2) (allow_empty))
                             ^^^^^^^
  Error: Directory "sub2" is outside the project rooted at "sub".
  The directory of a package must be inside its project.
  [1]

Absolute paths are rejected too:

  $ build_with_dir /tmp
  File "sub/dune-project", line 2, characters 23-27:
  2 | (package (name p) (dir /tmp) (allow_empty))
                             ^^^^
  Error: Directory "/tmp" is outside the project rooted at "sub".
  The directory of a package must be inside its project.
  [1]
