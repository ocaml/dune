Fetching the source of a package in a workspace with several contexts.

  $ export DUNE_CACHE=disabled
  $ mkrepo
  $ make_lockdir
  $ echo contents > tar-contents
  $ make_fetch_cache_project tar-contents

Contexts share downloads. The source can only be downloaded once:

  $ cp -r dune.lock other.lock
  $ write_workspace() {
  > cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$PWD/mock-opam-repository"))
  > (lock_dir
  >  (path other.lock)
  >  (repositories mock))
  > (context default)
  > (context (default (name other) (lock_dir other.lock)))
  > EOF
  > }
  $ write_workspace
  $ build_pkg test
  $ dune build _build/_private/other/.pkg/test/target

BUG: fetching a source for the default context also locks the other context,
which fails as its repository does not have the package (#19373):

  $ rm -r other.lock _build already-served
  $ build_pkg test
  File "default/.lock/_unknown_", line 1, characters 0-0:
  Error: Couldn't solve the package dependency formula.
  The following packages couldn't be found: test
  [1]
