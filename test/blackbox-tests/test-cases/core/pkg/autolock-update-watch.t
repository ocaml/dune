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

BUG: the running dune does not see a version released after it started.

  $ release 2
  $ make_named_package_project x 3.26 "(foo (= 2))"
  $ dune build @pkg-install 2>&1 | grep -E 'Error|Success'
  Error: Couldn't solve the package dependency formula.
  Error: Build failed with 1 error.
  [1]

  $ stop_dune > /dev/null

Starting dune again helps:

  $ dune build @pkg-install
