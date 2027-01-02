When installing a dev tool which already has a lockdir, detect the case where
the tool's lockfile is absent from the lockdir and relock.

  $ mkrepo

Make a fake ocamlformat package
  $ make_fake_ocamlformat "0.26.0"
  $ make_ocamlformat_opam_pkg "0.26.0"

  $ make_project_with_dev_tool_lockdir

Install ocamlformat once to generate the lockdir.
  $ dune tools install ocamlformat

Delete ocamlformat's lockfile.
  $ rm "$(tool_lock_dir ocamlformat)"/ocamlformat.pkg

Reinstall ocamlformat.
  $ dune tools install ocamlformat
  $ test -e "$(tool_lock_dir ocamlformat)"/ocamlformat.pkg
