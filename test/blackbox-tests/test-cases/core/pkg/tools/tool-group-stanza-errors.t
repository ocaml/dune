Error cases in the (tool_group ...) stanza itself.

  $ cat > dune-project <<EOF
  > (lang dune 3.25)
  > EOF

The tools field is required:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 3, characters 0-23:
  3 | (tool_group (lock_dir))
      ^^^^^^^^^^^^^^^^^^^^^^^
  Error: Field "tools" is missing
  [1]

Without lock_dir or inherit, the group is solved as with an empty lock_dir:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group (tools ocamlformat))
  > EOF
  $ dune build

A group must declare at least one tool:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools)
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 1-8:
  4 |  (tools)
       ^^^^^^^
  Error: A tool group must declare at least one tool.
  [1]

A group with several tools must be named:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools foo bar))
  > EOF
  $ dune build
  File "dune-workspace", lines 3-4, characters 0-29:
  3 | (tool_group
  4 |  (tools foo bar))
  Error: A tool group with several tools must have a (name ...) field.
  [1]

A tool must be a valid opam package name:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools foo/bar)
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 8-15:
  4 |  (tools foo/bar)
              ^^^^^^^
  Error: "foo/bar" is an invalid package dependency.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: foo_bar would be a correct package dependency
  [1]

Unknown fields are rejected:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools ocamlformat)
  >  (binaries ocamlformat)
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 5, characters 2-10:
  5 |  (binaries ocamlformat)
        ^^^^^^^^
  Error: Unknown field "binaries"
  [1]

Group names must be valid tool names:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (name foo/bar)
  >  (tools ocamlformat)
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 7-14:
  4 |  (name foo/bar)
             ^^^^^^^
  Error: "foo/bar" is an invalid tool name.
  Tool names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: foo_bar would be a correct tool name
  [1]

A tool has at most one constraint:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools (ocamlformat (= 0.27.0) (executables ocamlformat) (>= 0.26.0)))
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 58-69:
  4 |  (tools (ocamlformat (= 0.27.0) (executables ocamlformat) (>= 0.26.0)))
                                                                ^^^^^^^^^^^
  Error: A tool may have only one constraint.
  [1]

A tool lists its executables at most once:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools (ocamlformat (executables ocamlformat) (executables ocamlformat)))
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 47-72:
  4 |  (tools (ocamlformat (executables ocamlformat) (executables ocamlformat)))
                                                     ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: A tool may have only one "executables" field.
  [1]

A malformed constraint is reported:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (tool_group
  >  (tools (ocamlformat (and) (executables ocamlformat)))
  >  (lock_dir))
  > EOF
  $ dune build
  File "dune-workspace", line 4, characters 21-26:
  4 |  (tools (ocamlformat (and) (executables ocamlformat)))
                           ^^^^^
  Error: Logical operators with no arguments was deleted in version 3.9 of the
  dune language.
  [1]

Developer tools are not configured through the path of a lock directory:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir
  >  (path _build/.dev-tools.locks/ocamlformat))
  > EOF
  $ dune build
  File "dune-workspace", lines 2-3, characters 0-54:
  2 | (lock_dir
  3 |  (path _build/.dev-tools.locks/ocamlformat))
  Error: The lock directories of developer tools cannot be configured.
  Hint: Declare the tool with a (tool_group ...) stanza instead.
  [1]
