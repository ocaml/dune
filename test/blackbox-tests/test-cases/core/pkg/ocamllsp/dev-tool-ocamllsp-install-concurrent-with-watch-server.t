Exercise installing ocamllsp while dune is running in watch mode.

  $ mkrepo
  $ make_mock_ocamllsp_package
  $ mk_ocaml 5.2.0

  $ setup_ocamllsp_workspace

  $ make_named_package_project foo 3.18 "(ocaml (= 5.2.0))"
  $ dune build

  $ cat > foo.ml <<EOF
  > let () = print_endline "hi"
  > EOF

  $ cat > dune <<EOF
  > (executable (public_name foo))
  > EOF

  $ dune build --watch >.#watch-output 2>&1 &
  $ dune rpc ping --wait
  Server appears to be responding normally
  $ wait_for_line_with_timeout .#watch-output \
  >   "Success, waiting for filesystem changes..." 200

The watch server locks and builds the tool. Bound the wait so that the server is
shut down even if this hangs.

  $ $timeout 10 dune tools exec ocamllsp
       Running 'ocamllsp'
  hello from fake ocamllsp

The server is still responsive, and the tool is installed.

  $ dune rpc ping
  Server appears to be responding normally
  $ dune tools which ocamllsp
  $TESTCASE_ROOT/_build/_private/default/.dev-tool/ocaml-lsp-server/ocaml-lsp-server/target/bin/ocamllsp

  $ dune shutdown
  $ wait
