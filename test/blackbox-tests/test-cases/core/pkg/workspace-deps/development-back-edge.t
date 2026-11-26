A locked package depends on a workspace package, which depends back on the
locked package only for its own development. Installing the workspace package
for the locked package doesn't need its development dependencies, so this
is not a cycle.

  $ mkrepo

  $ mkpkg consumer <<EOF
  > depends: [ "ws" ]
  > EOF

  $ write_workspace() {
  > cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir (repositories mock) (qualifiers $1))
  > (repository (name mock) (url "$(default_repo_path)"))
  > EOF
  > }

  $ write_lockdir_consumer_rule

A test tool marked post can depend on the package under test. It isn't
needed when tests are disabled:

  $ write_workspace ""
  $ make_named_package_project ws 3.26 "(consumer (and :with-test :post))"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)
  $ dune pkg validate-lockdir

Lock it for workspace tests, but don't require it to install the workspace
package:

  $ write_workspace "with-test"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune describe pkg list-locked-dependencies
  Dependencies of local packages locked in dune.lock
  - Immediate dependencies of local package ws.dev
    
    - consumer.0.0.1 (test only)
  $ dune build out

The workspace package depends on the locked package for its tests:

  $ make_named_package_project ws 3.26 "(consumer :with-test)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build out

The workspace package depends on the locked package for its development setup:

  $ write_workspace "with-dev-setup"
  $ make_named_package_project ws 3.26 "(consumer :with-dev-setup)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build out

A post dependency for development setup is needed even with tests disabled:

  $ make_named_package_project ws 3.26 "(consumer (and :with-dev-setup :post))"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build out

The workspace package depends on the locked package for its documentation:

  $ write_workspace "with-doc"
  $ make_named_package_project ws 3.26 "(consumer :with-doc)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build out

An unconditional back-edge is a cycle. Locking doesn't look for cycles, but
building reports it:

  $ write_workspace "with-test"
  $ make_named_package_project ws 3.26 consumer
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build out
  Error: Dependency cycle between packages:
     ws
  -> consumer
  -> ws
  -> required by _build/default/.pkg/consumer/_install
  -> required by _build/default/out
  [1]
