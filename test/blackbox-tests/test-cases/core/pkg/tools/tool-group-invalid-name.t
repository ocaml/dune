A tool whose name is not a valid opam package name.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"
  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (tool_group
  >  (tools (./ocamlformat (executables bar)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF

  $ dune tools exec foo
  File "dune-workspace", line 7, characters 9-22:
  7 |  (tools (./ocamlformat (executables bar)))
               ^^^^^^^^^^^^^
  Error: "./ocamlformat" is an invalid opam package name.
  Package names can contain letters, numbers, '-', '_' and '+', and need to
  contain at least a letter.
  Hint: __ocamlformat would be a correct opam package name
  [1]
