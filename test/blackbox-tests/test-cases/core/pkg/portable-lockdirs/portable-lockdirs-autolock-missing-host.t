Automatic locking needs both the host OS and architecture. Hide uname in a
fresh workspace so a missing probe cannot be masked by an existing lock.

  $ mkrepo
  $ mkpkg foo
  $ create_mock_repo
  $ enable_pkg
  $ write_portable_lockdirs_project
  $ dune_bin=$(command -v dune)
  $ autolock=_build/_private/default/.lock/dune.lock

CR: portable autolocking currently solves for the four default platforms
instead of reporting that the host platform is incomplete.

  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" build "$autolock")
  $ sed -n '/^(solved_for_platforms/,$p' "$autolock/lock.dune"
  (solved_for_platforms
   ((arch x86_64)
    (os linux))
   ((arch arm64)
    (os linux))
   ((arch x86_64)
    (os macos))
   ((arch arm64)
    (os macos)))
  $ (unset DUNE_CONFIG__OS; PATH="$PWD" "$dune_bin" build "$autolock")
  $ sed -n '/^(solved_for_platforms/,$p' "$autolock/lock.dune"
  (solved_for_platforms
   ((arch x86_64)
    (os linux))
   ((arch arm64)
    (os linux))
   ((arch x86_64)
    (os macos))
   ((arch arm64)
    (os macos)))

Non-portable locking does not require a platform description.

  $ export DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled
  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" build "$autolock")
  $ test -f "$autolock/foo.pkg"
