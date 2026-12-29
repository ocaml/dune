`dune build @ocaml-index` uses ocaml-index once it is installed as a dev tool.

  $ mkrepo
  $ mkpkg ocaml-index <<'EOF'
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/ocaml-index" ]
  >   [ "sh" "-c" "echo 'echo ocaml-index from the dev tool >&2' >> %{bin}%/ocaml-index" ]
  >   [ "sh" "-c" "echo 'while [ $1 != -o ]; do shift; done; touch $2' >> %{bin}%/ocaml-index" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/ocaml-index" ]
  > ]
  > EOF
  $ create_mock_repo
  $ enable_pkg
  $ make_dune_project 3.26
  $ cat > dune <<EOF
  > (library (name foo))
  > EOF
  $ touch foo.ml

  $ dune tools install ocaml-index > /dev/null 2>&1

The check alias does not run it:

  $ dune build @check
  $ dune build @ocaml-index 2>&1 | grep "dev tool"
  ocaml-index from the dev tool
