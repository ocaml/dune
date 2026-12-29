Changing a tool group locks it again the next time one of its tools runs.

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
  >  (tools (foo (= $1) (executables foo)))
  >  (lock_dir (repositories mock)))
  > (tool_group
  >  (tools (ocaml-lsp-server (= $1) (executables ocamllsp)))
  >  (lock_dir (repositories mock)))
  > EOF
  > }

  $ write_workspace 1
  $ dune tools install foo
  $ dune exec foo
  foo 1
  $ dune tools exec ocamllsp
       Running 'ocamllsp'
  ocamllsp 1

Change the version of the tools:

  $ write_workspace 2

Running a tool of the group uses the new version:

  $ dune exec foo
  foo 2

A group replacing a builtin dev tool is relocked, like the builtin:

  $ dune tools exec ocamllsp
       Running 'ocamllsp'
  ocamllsp 2
