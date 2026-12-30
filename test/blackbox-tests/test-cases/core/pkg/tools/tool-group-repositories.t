Tools that do not set their repositories use the default ones, not the ones of the
lock directory of the project.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "foo from mock"
  $ make_mock_dev_tool_package bar bar "bar from mock"
  $ make_mock_dev_tool_package ocamlformat ocamlformat "ocamlformat from mock"
  $ mkdir -p other/packages/bar
  $ cp -r mock-opam-repository/packages/bar/bar.0.0.1 other/packages/bar
  $ dune_cmd subst "from mock" "from other" other/packages/bar/bar.0.0.1/opam

Fail rather than fetch the default repositories:

  $ export GIT_ALLOW_PROTOCOL=file

The lock directory of the project is not the default one:

  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (repository
  >  (name other)
  >  (url "file://$PWD/other"))
  > (context
  >  (default
  >   (lock_dir custom.lock)))
  > (lock_dir
  >  (path custom.lock)
  >  (repositories mock))
  > (tool_group
  >  (tools (foo (executables foo))))
  > (tool_group
  >  (tools (bar (executables bar)))
  >  (lock_dir (repositories other)))
  > EOF

A tool group:

  $ dune tools exec foo 2>&1 | grep -o "transport 'https' not allowed" | sort -u
  transport 'https' not allowed
  [1]

A builtin tool:

  $ dune tools exec ocamlformat 2>&1 \
  > | grep -o "transport 'https' not allowed" | sort -u
  transport 'https' not allowed
  [1]

A tool group can use other repositories:

  $ dune tools exec bar
  Solution for _build/.dev-tools.locks/bar:
  - bar.0.0.1
       Running 'bar'
  bar from other

A tool can be pinned to a directory with an opam directory without files:

  $ mkrepo
  $ make_mock_dev_tool_package pinned pinned "hello from pinned"
  $ mkdir -p src/opam
  $ mv "$mock_packages/pinned/pinned.0.0.1/opam" src/opam/opam
  $ cat > dune-workspace <<EOF2
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (pin
  >  (name pinned)
  >  (url "file://$PWD/src")
  >  (package (name pinned)))
  > (tool_group
  >  (tools (pinned (executables pinned)))
  >  (lock_dir (repositories mock) (pins pinned)))
  > EOF2
  $ dune tools exec pinned
  Solution for _build/.dev-tools.locks/pinned:
  - pinned.dev
       Running 'pinned'
  hello from pinned
