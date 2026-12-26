Changing a tool group after locking it makes its lock dir out of sync.

  $ mkrepo
  $ mktool() {
  > mkpkg $1 $2 <<EOF
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/$3" ]
  >   [ "sh" "-c" "echo 'echo $3 $2' >> %{bin}%/$3" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/$3" ]
  > ]
  > EOF
  > }
  $ mktool foo 1 foo
  $ mktool foo 2 foo
  $ mktool ocaml-lsp-server 1 ocamllsp
  $ mktool ocaml-lsp-server 2 ocamllsp

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ write_workspace() {
  > cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (= $1)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools (ocaml-lsp-server (= $1) (executables ocamllsp)))
  >  (lock_dir (repositories mock)))
  > EOF
  > }

  $ write_workspace 1
  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.1
  $ dune exec foo
  foo 1
  $ dune tools exec ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-lsp-server.1
       Running 'ocamllsp'
  ocamllsp 1

Change the version of the tools:

  $ write_workspace 2

Running a tool of the group reports the lock dir as out of sync:

  $ dune exec foo
  File "dune-workspace", lines 6-8, characters 0-65:
  6 | (tool_group
  7 |  (tools (foo (= 2)))
  8 |  (lock_dir (repositories mock)))
  Error: The lock dir is not in sync with the tool group "foo"
  Hint: run dune tools install foo
  File "dune-workspace", lines 9-11, characters 0-101:
   9 | (tool_group
  10 |  (tools (ocaml-lsp-server (= 2) (executables ocamllsp)))
  11 |  (lock_dir (repositories mock)))
  Error: The lock dir is not in sync with the tool group "ocaml-lsp-server"
  Hint: run dune tools install ocaml-lsp-server
  [1]

Installing the group again relocks it, but any other out of sync group still
prevents running tools:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - foo.2
  $ dune exec foo
  File "dune-workspace", lines 9-11, characters 0-101:
   9 | (tool_group
  10 |  (tools (ocaml-lsp-server (= 2) (executables ocamllsp)))
  11 |  (lock_dir (repositories mock)))
  Error: The lock dir is not in sync with the tool group "ocaml-lsp-server"
  Hint: run dune tools install ocaml-lsp-server
  [1]

A group replacing a builtin dev tool is relocked, like the builtin:

  $ dune tools exec ocamllsp
  Solution for _build/.dev-tools.locks/ocaml-lsp-server:
  - ocaml-lsp-server.2
       Running 'ocamllsp'
  ocamllsp 2
  $ dune exec foo
  foo 2
