Install actions should have the switch directory prepared:

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (install (system "find %{prefix} | sort"))
  > EOF

  $ build_pkg test 2>&1 | censor
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/bin
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/doc
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/doc/test
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/etc
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/etc/test
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/lib
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/lib/stublibs
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/lib/test
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/lib/toplevel
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/man
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/sbin
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/share
  $PWD/_build/.sandbox/$DIGEST/default/.pkg/test/_install/share/test
