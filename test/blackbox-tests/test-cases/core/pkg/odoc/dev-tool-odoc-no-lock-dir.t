Exercise the behaviour of "dune ocaml doc" when run in a
dune project with no lockdir.

Use a mock repository so auto-locking does not access the network.

  $ mkrepo
  $ make_mock_odoc_package
  $ mk_ocaml 5.2.0
  $ setup_odoc_workspace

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
  $ dune ocaml doc
  hello from fake odoc
  hello from fake odoc
  File "_doc/_html/_unknown_", line 1, characters 0-0:
  Error: Rule failed to produce directory "_doc/_html/odoc.support"
  File "_doc/_odoc_pages/foo/_unknown_", line 1, characters 0-0:
  Error: Rule failed to generate the following targets:
  - _doc/_odoc_pages/foo/page-index.odoc
  [1]
  $ test -f _build/_private/default/.lock/dune.lock/lock.dune
