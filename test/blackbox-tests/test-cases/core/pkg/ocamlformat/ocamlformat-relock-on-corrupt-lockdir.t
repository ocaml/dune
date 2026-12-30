The lockdir of a dev tool is a target: it is generated again when one of its
files is missing.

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
