A locked package depends on a workspace package, which depends back on the
locked package only for its own development. The solver selects the back-edge
only when the corresponding development feature is enabled.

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

A test tool can depend on the package under test. It isn't needed when
tests are disabled:

  $ write_workspace ""
  $ make_named_package_project ws 3.26 "(consumer :with-test)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)
  $ dune pkg validate-lockdir

Lock it for workspace tests:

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

The workspace package depends on the locked package for its development setup:

  $ write_workspace "with-dev-setup"
  $ make_named_package_project ws 3.26 "(consumer :with-dev-setup)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir

The workspace package depends on the locked package for its documentation:

  $ write_workspace "with-doc"
  $ make_named_package_project ws 3.26 "(consumer :with-doc)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir

An unconditional back-edge is also included in the lock directory:

  $ write_workspace "with-test"
  $ make_named_package_project ws 3.26 consumer
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
