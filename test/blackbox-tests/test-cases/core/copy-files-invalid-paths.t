Invalid `copy_files` patterns should report a user error instead of crashing
with an internal error or assertion failure.

  $ make_dune_project 3.16

`(copy_files (enabled_if false) (files .))` at the workspace root should not
fail during rule generation:

  $ cat > dune <<'EOF'
  > (copy_files (enabled_if false) (files .))
  > EOF

  $ dune build @default 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.Local.parent:exn t is root", { t = "." })
  [1]

`(copy_files .)` at the workspace root:

  $ cat > dune <<'EOF'
  > (copy_files .)
  > EOF

  $ dune build @default 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.parent:exn t is root", { t = In_source_tree "." })
  [1]

`(copy_files /)` with an absolute root path:

  $ cat > dune <<'EOF'
  > (copy_files /)
  > EOF

  $ dune build @default 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Path.parent:exn t is root", { t = External "/" })
  [1]

`(copy_files _build/default/foo/*.txt)` referencing the build directory:

  $ cat > dune <<'EOF'
  > (copy_files _build/default/foo/*.txt)
  > EOF

  $ dune build @default 2>&1 | sed '/^Raised at /,$d; s/File "[^"]*", line [0-9]*, characters [0-9-]*:/File <redacted>:/g'
  File <redacted>:
  File <redacted>: Assertion
  failed
  [1]
