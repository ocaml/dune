Checks whether dev-tool locking takes custom build directories correctly into account.

Set up some ocamlformat that we want to install.

  $ ocamlformat_version="0.26.2"
  $ make_fake_ocamlformat "${ocamlformat_version}"
  $ make_ocamlformat_opam_pkg "${ocamlformat_version}"

  $ cat > .ocamlformat <<EOF
  > version = ${ocamlformat_version}
  > EOF

  $ custom_build_dir="_other_build"
  $ make_project_with_dev_tool_lockdir
  $ enable_pkg

Install our fake ocamlformat, making sure to override the build directory.

  $ dune tools install ocamlformat --build-dir="${custom_build_dir}"

This should've worked and picked up our ocamlformat from the repositories of the
project. But also, we should now have a lock dir in our custom build dir only.

  $ test -e "$(tool_lock_dir ocamlformat "$custom_build_dir")"/lock.dune
  $ test -e "$(tool_lock_dir ocamlformat)"
  [1]

Passing the same build directory as an absolute path also works.

  $ dune tools install ocamlformat --build-dir="$PWD/$custom_build_dir"
