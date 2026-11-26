A locked package depends on a workspace package, which depends back on the
locked package only for its own development. Installing the workspace package
for the locked package doesn't need its development dependencies, so this
is not a cycle.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg consumer <<EOF
  > depends: [ "ws" ]
  > EOF

  $ write_project() {
  > cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package (name ws) (allow_empty) (depends $1))
  > EOF
  > }

  $ write_workspace() {
  > cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir
  >  (repositories mock)
  >  (qualifiers $1))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > EOF
  > }

  $ cat > dune <<'EOF'
  > (rule
  >  (target result)
  >  (deps (package consumer))
  >  (action (write-file %{target} done)))
  > EOF

The workspace package depends on the locked package for its tests:

  $ write_workspace "with-test"
  $ write_project "(consumer :with-test)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build result

The workspace package depends on the locked package for its development setup:

  $ write_workspace "with-dev-setup"
  $ write_project "(consumer :with-dev-setup)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build result

The workspace package depends on the locked package for its documentation:

  $ write_workspace "with-doc"
  $ write_project "(consumer :with-doc)"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build result

An unconditional back-edge is a cycle. Locking doesn't look for cycles, but
building reports it:

  $ write_workspace "with-test"
  $ write_project "consumer"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  $ dune build result
  Error: Dependency cycle between packages:
     ws
  -> consumer
  -> ws
  -> required by _build/default/.pkg/consumer/_install
  -> required by _build/default/result
  [1]
