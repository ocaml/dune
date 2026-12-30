Requesting a build from an idle dune after its git opam repository was updated.
The repository is outside the workspace, so dune does not watch it.

  $ mkrepo
  $ mock_packages="$PWD/$mock_packages"
  $ repo="$PWD/mock-opam-repository"
  $ git -C "$repo" init --quiet
  $ release() {
  >   mkpkg foo $1 < /dev/null
  >   git -C "$repo" add -A
  >   git -C "$repo" commit --quiet -m "version $1"
  > }

  $ release 1
  $ mkdir project
  $ cd project
  $ add_mock_repo_if_needed "git+file://$repo"
  $ enable_pkg
  $ make_named_package_project x 3.26 foo
  $ start_dune
  $ dune build @pkg-install
  Success
  $ ls _build/_private/default/.lock/dune.lock | grep foo
  foo.1.pkg

BUG: the new version is not noticed.

  $ release 2
  $ dune build @pkg-install
  Success
  $ ls _build/_private/default/.lock/dune.lock | grep foo
  foo.1.pkg

  $ stop_dune > /dev/null

Starting dune again helps:

  $ dune build @pkg-install
  $ ls _build/_private/default/.lock/dune.lock | grep foo
  foo.2.pkg
