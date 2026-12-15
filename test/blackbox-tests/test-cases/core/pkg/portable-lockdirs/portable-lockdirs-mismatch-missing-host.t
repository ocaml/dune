An explicit platform need not specify an architecture, even when the host
architecture is unknown. Hide uname so Dune cannot detect it.

  $ mkrepo
  $ mkpkg foo
  $ create_mock_repo
  $ enable_pkg
  $ write_portable_lockdirs_project
  $ dune_bin=$(command -v dune)
  $ write_portable_lockdir_workspace <<'EOF'
  > (lock_dir
  >  (repositories mock)
  >  (solve_for_platforms ((os openbsd))))
  > EOF
  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" pkg lock)
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.0.0.1

Reading this lock on Linux should report the mismatch at the lockfile,
without suggesting a partial platform.
CR: The hint currently suggests Linux on every architecture.

  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" build @pkg-install)
  File "dune.lock/lock.dune", line 9, characters 22-36:
  9 | (solved_for_platforms ((os openbsd)))
                            ^^^^^^^^^^^^^^
  Error: The lockdir does not contain a solution compatible with the current
  platform.
  The current platform is:
  - os = linux
  - os-distribution = ubuntu
  - os-family = debian
  - os-version = 24.11
  - sys-ocaml-version = 5.4.0+fake
  Hint: Try adding the following to dune-workspace:
  Hint: (lock_dir (solve_for_platforms ((os linux))))
  Hint: ...and then rerun 'dune pkg lock'
  [1]
