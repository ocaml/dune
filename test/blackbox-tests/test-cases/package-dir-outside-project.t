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

Paths that leave the project should be rejected, but are currently accepted:

  $ build_with_dir ..
  $ build_with_dir ../other

A sibling directory sharing a prefix with the project is still outside it:

  $ build_with_dir ../sub2

Absolute paths should be rejected too, but currently crash:

  $ build_with_dir /tmp 2>&1 | head -n 5
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Local.relative: received absolute path", { t = "sub"; path = "/tmp" })
  [1]
