In portable lockdir mode, local package dependencies guarded by unset platform
variables (such as os-distribution != "alpine") must be retained during
reachability pruning just as they were during solving.

  $ mkrepo
  $ add_mock_repo_if_needed
  $ mkpkg foo 1.0.0

  $ cat > dune-project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends (foo (<> :os-distribution alpine))))
  > EOF

  $ DUNE_CONFIG__PORTABLE_LOCK_DIR=enabled dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1.0.0
  $ ls dune.lock
  foo.1.0.0.pkg
  lock.dune
