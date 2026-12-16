A rule that refers to a tool of a group.

  $ mkrepo
  $ make_mock_dev_tool_package foo foo "hello from foo"

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools foo)
  >  (lock_dir (repositories mock)))
  > EOF
  $ cat > dune <<EOF
  > (rule
  >  (alias runfoo)
  >  (action (run %{bin:foo})))
  > EOF

The group is locked and foo is built:

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1



  $ dune exec foo
  hello from foo

Rules do not see it. The error does not mention the group. See #16196.

  $ dune build @runfoo
  File "dune", line 3, characters 14-24:
  3 |  (action (run %{bin:foo})))
                    ^^^^^^^^^^
  Error: Program foo not found in the tree or in PATH
   (context: default)
  [1]

The same with a group that inherits the context. The project depends on dep:

  $ mkpkg dep <<EOF
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends dep))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools foo)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - dep.0.0.1


  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1



  $ dune exec foo
  hello from foo

  $ dune build @runfoo
  File "dune", line 3, characters 14-24:
  3 |  (action (run %{bin:foo})))
                    ^^^^^^^^^^
  Error: Program foo not found in the tree or in PATH
   (context: default)
  [1]

Nor with the environment of "dune tools env": dune drops PATH entries that
point into _build.

  $ (eval $(dune tools env) && dune build @runfoo)
  File "dune", line 3, characters 14-24:
  3 |  (action (run %{bin:foo})))
                    ^^^^^^^^^^
  Error: Program foo not found in the tree or in PATH
   (context: default)
  [1]
