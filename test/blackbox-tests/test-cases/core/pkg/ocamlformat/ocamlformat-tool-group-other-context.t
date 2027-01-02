Formatting the default context with a tool group that inherits another context.
Such a group is only usable from the context it inherits.

  $ mkrepo
  $ make_mock_dev_tool_package ocamlformat ocamlformat "formatted by the group"
  $ make_fake_ocamlformat_from_path

  $ make_named_package_project x 3.26
  $ touch .ocamlformat
  $ echo "let x = 1" > foo.ml
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (lock_dir (repositories mock))
  > (lock_dir
  >  (path other.lock)
  >  (repositories mock))
  > (context default)
  > (context (default (name other) (lock_dir other.lock)))
  > (tool_group
  >  (tools (ocamlformat (executables ocamlformat)))
  >  (inherit (context other)))
  > EOF
  $ dune pkg lock other.lock > /dev/null 2>&1

  $ dune build @_build/default/fmt 2>&1 | grep "^+[^+]"
  +fake ocamlformat from PATH
  [1]

Installing the group does not change this:

  $ dune tools install ocamlformat > /dev/null 2>&1
  $ dune build @_build/default/fmt 2>&1 | grep "^+[^+]"
  +fake ocamlformat from PATH
  [1]

Nor does it make the group's ocamlformat available to other tools:

  $ dune tools env | grep -c "dev-tool/ocamlformat/"
  0
  [1]

Conversely, a group that inherits the default context is not used in the other
one:

  $ dune_cmd subst 'inherit \(context other' 'inherit (context default' dune-workspace
  $ dune pkg lock dune.lock > /dev/null 2>&1
  $ dune tools install ocamlformat > /dev/null 2>&1
  $ dune build @_build/other/fmt 2>&1 | grep "^+[^+]"
  +fake ocamlformat from PATH
  [1]
  $ dune build @_build/default/fmt 2>&1 | grep "^+[^+]"
  +formatted by the group
  [1]

BUG: the group's ocamlformat is made available to other tools:

  $ dune tools env | grep -c "dev-tool/ocamlformat/"
  1
