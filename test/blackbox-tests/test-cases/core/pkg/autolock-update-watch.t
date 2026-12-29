Locking a project automatically while dune runs in watch mode, after its git opam
repository was updated.

  $ mkrepo
  $ git -C mock-opam-repository init --quiet
  $ release() {
  >   mkpkg foo $1 < /dev/null
  >   git -C mock-opam-repository add -A
  >   git -C mock-opam-repository commit --quiet -m "version $1"
  > }
  $ add_mock_repo_if_needed "git+file://$PWD/mock-opam-repository"
  $ enable_pkg

  $ release 1
  $ make_named_package_project x 3.26 "(foo (= 1))"
  $ start_dune
  $ dune build @pkg-install
  Success

The running dune sees a version released after it started:

  $ release 2
  $ make_named_package_project x 3.26 "(foo (= 2))"
  $ dune build @pkg-install
  Success

  $ stop_dune > /dev/null
