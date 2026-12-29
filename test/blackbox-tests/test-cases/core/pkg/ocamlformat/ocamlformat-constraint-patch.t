Constraining a builtin dev tool with a "tool_group" stanza, when one of its
dependencies has extra files. The project must still build after the tool is
locked.

  $ mkrepo
  $ make_mock_dev_tool_package ocamlformat ocamlformat "formatted"
  $ echo 'depends: [ "patched" ]' >> "$mock_packages/ocamlformat/ocamlformat.0.0.1/opam"
  $ mkpkg patched 0.0.1 </dev/null
  $ mkpkg patched 0.0.2 </dev/null
  $ mkdir "$mock_packages/patched/patched.0.0.1/files"
  $ touch "$mock_packages/patched/patched.0.0.1/files/fix.patch"

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (lock_dir (repositories mock))
  > (tool_group
  >  (tools (ocamlformat (executables ocamlformat)))
  >  (lock_dir
  >   (constraints (patched (= 0.0.1)))
  >   (repositories mock)))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF

  $ dune tools install ocamlformat
  $ grep version $(tool_lock_dir ocamlformat)/patched.pkg
  (version 0.0.1)
  $ dune build
  $ dune tools exec ocamlformat
       Running 'ocamlformat'
  formatted
