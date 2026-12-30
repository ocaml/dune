Automatic locking with a local repository that contains a symlink.

  $ mkrepo
  $ mkpkg foo 1 < /dev/null
  $ mv mock-opam-repository/packages/foo foo-versions
  $ ln -s "$PWD/foo-versions" mock-opam-repository/packages/foo
  $ add_mock_repo_if_needed
  $ enable_pkg
  $ make_named_package_project x 3.26 foo
  $ dune build @pkg-install
  $ ls _build/_private/default/.lock/dune.lock | grep foo
  foo.1.pkg

A version added behind the symlink is noticed:

  $ cp -r foo-versions/foo.1 foo-versions/foo.2
  $ dune build @pkg-install
  $ ls _build/_private/default/.lock/dune.lock | grep foo
  foo.2.pkg

A cycle of symlinks is not followed forever:

  $ mkdir mock-opam-repository/.links
  $ ln -s "$PWD/mock-opam-repository" mock-opam-repository/.links/cycle
  $ dune build @pkg-install
