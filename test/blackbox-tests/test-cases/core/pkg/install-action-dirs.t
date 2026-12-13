Install actions should have the switch directory prepared:

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (install (system "find %{prefix} | sort"))
  > EOF

  $ build_pkg test 2>&1 | censor
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/bin
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/doc
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/doc/test
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/etc
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/etc/test
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/lib
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/lib/stublibs
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/lib/test
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/lib/toplevel
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/man
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/sbin
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/share
  $PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/test/target/share/test
