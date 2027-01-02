Invalid `copy_files` patterns should report a user error instead of crashing
with an internal error or assertion failure.

  $ make_dune_project 3.16

`(copy_files (enabled_if false) (files .))` at the workspace root should not
fail during rule generation:

  $ cat > dune <<'EOF'
  > (copy_files (enabled_if false) (files .))
  > EOF

  $ dune build @default

`(copy_files .)` at the workspace root:

  $ cat > dune <<'EOF'
  > (copy_files .)
  > EOF

  $ dune build @default
  File "dune", line 1, characters 12-13:
  1 | (copy_files .)
                  ^
  Error: Invalid copy_files pattern ".". The format is <dir>/<glob>.
  [1]

`(copy_files /)` with an absolute root path:

  $ cat > dune <<'EOF'
  > (copy_files /)
  > EOF

  $ dune build @default
  File "dune", line 1, characters 12-13:
  1 | (copy_files /)
                  ^
  Error: Invalid copy_files pattern "/". The format is <dir>/<glob>.
  [1]

`(copy_files _build/default/foo/*.txt)` referencing the build directory:

  $ cat > dune <<'EOF'
  > (copy_files _build/default/foo/*.txt)
  > EOF

  $ dune build @default
  File "dune", line 1, characters 12-36:
  1 | (copy_files _build/default/foo/*.txt)
                  ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Cannot copy files from the build directory _build/default/foo.
  [1]
