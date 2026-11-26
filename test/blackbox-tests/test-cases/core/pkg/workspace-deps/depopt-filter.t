A locked package depends on a workspace package, which optionally depends back
on the locked package. Whether that optional edge exists is decided by its
filter, evaluated for the selected platform.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg consumer <<EOF
  > depends: [ "ws" ]
  > EOF

  $ write_project() {
  > cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package (name main) (allow_empty) (depends consumer))
  > (package (name ws) (allow_empty) (depopts $1))
  > EOF
  > }

  $ cat > dune <<'EOF'
  > (rule
  >  (target result)
  >  (deps (package consumer))
  >  (action (write-file %{target} done)))
  > EOF

  $ lock_and_build() {
  >   rm -rf _build
  >   dune pkg lock &&
  >   DUNE_CONFIG__OS=linux DUNE_CONFIG__ARCH=x86_64 dune build result
  > }

The optional back-edge is filtered out on this platform, so it is not a cycle:

  $ write_project '(consumer (= :os "never"))'
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1

The optional back-edge applies on this platform, so it is a cycle:

  $ write_project '(consumer (<> :os "never"))'
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  Error: Dependency cycle between packages:
     ws
  -> consumer
  -> ws
  -> required by _build/default/.pkg/consumer/_install
  -> required by _build/default/result
  [1]

The optional back-edge's version constraint is not satisfied by the locked
consumer.0.0.1. Only filters decide whether the edge exists, so it is still a
cycle:

  $ write_project '(consumer (>= 2))'
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  Error: Dependency cycle between packages:
     ws
  -> consumer
  -> ws
  -> required by _build/default/.pkg/consumer/_install
  -> required by _build/default/result
  [1]
