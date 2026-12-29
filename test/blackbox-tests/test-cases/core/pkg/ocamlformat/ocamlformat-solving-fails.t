When an OCamlFormat version does not exist, "dune fmt" would fail with a
solving error.

  $ mkrepo

Make a project with no dependency on OCamlFormat.
  $ make_project_with_dev_tool_lockdir

Update ".ocamlformat" file with unknown version of OCamlFormat.
  $ cat > .ocamlformat <<EOF
  > version = 0.26.9
  > EOF

Format, it shows the solving error.
  $ DUNE_CONFIG__LOCK_DEV_TOOL=enabled dune fmt
  Error: Unable to lock the tool "ocamlformat":
  Couldn't solve the package dependency formula.
  The following packages couldn't be found: ocamlformat
  -> required by _build/_private/default/.dev-tool-locks/ocamlformat
  -> required by read lock directory
     _build/_private/default/.dev-tool-locks/ocamlformat
  -> required by alias fmt
  [1]
