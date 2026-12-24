Dev tools with an absolute build directory.

  $ mkdir proj
  $ cd proj
  $ make_fake_ocamlformat "0.26.2"
  $ make_ocamlformat_opam_pkg "0.26.2"
  $ dev_tool_lock_dir="_other_build/.dev-tools.locks/ocamlformat"
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg

The build directory is inside the workspace, given as an absolute path.
BUG: dune crashes.

  $ dune fmt --preview --build-dir="$PWD/_other_build" 2>err
  [1]
  $ grep 'Local.relative' err
    ("Local.relative: received absolute path",
  $ dune tools install ocamlformat --build-dir="$PWD/_other_build" 2>err
  [1]
  $ grep 'Local.relative' err
    ("Local.relative: received absolute path",

The build directory is outside the workspace.
BUG: dune crashes.

  $ dune fmt --preview --build-dir="$PWD/../outside" 2>err
  [1]
  $ grep 'Local.relative' err
    ("Local.relative: received absolute path",
  $ dune tools install ocamlformat --build-dir="$PWD/../outside" 2>err
  [1]
  $ grep 'Local.relative' err
    ("Local.relative: received absolute path",
