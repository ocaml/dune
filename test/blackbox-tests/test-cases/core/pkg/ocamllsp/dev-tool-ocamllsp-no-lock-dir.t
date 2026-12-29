Exercise the behaviour of "dune tools exec ocamllsp" when run in a
dune project with no lockdir.

Use a mock repository so auto-locking does not access the network.

  $ mkrepo
  $ make_mock_ocamllsp_package
  $ mk_ocaml 5.2.0
  $ setup_ocamllsp_workspace

  $ cat > dune-project <<EOF
  > (lang dune 3.16)
  > 
  > (package
  >  (name foo)
  >  (allow_empty))
  > EOF

Auto-locking finds a solution that contains no compiler, so nothing constrains
the compiler of the tool.

  $ test ! -e dune.lock
  $ dune tools exec ocamllsp
       Running 'ocamllsp'
  hello from fake ocamllsp
  $ test -f _build/_private/default/.lock/dune.lock/lock.dune
