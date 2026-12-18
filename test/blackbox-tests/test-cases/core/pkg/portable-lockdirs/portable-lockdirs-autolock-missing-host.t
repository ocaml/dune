Automatic locking needs both the host OS and architecture. Hide uname in a
fresh workspace so a missing probe cannot be masked by an existing lock.

  $ mkrepo
  $ mkpkg foo
  $ create_mock_repo
  $ enable_pkg
  $ write_portable_lockdirs_project
  $ dune_bin=$(command -v dune)
  $ autolock=_build/_private/default/.lock/dune.lock

  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" build "$autolock")
  Error: Could not determine the current operating system and architecture.
  -> required by _build/_private/default/.lock/dune.lock
  Hint: On Unix, check that uname is available on PATH.
  [1]
  $ test ! -e "$autolock"
  $ (unset DUNE_CONFIG__OS; PATH="$PWD" "$dune_bin" build "$autolock")
  Error: Could not determine the current operating system and architecture.
  -> required by _build/_private/default/.lock/dune.lock
  Hint: On Unix, check that uname is available on PATH.
  [1]
  $ test ! -e "$autolock"

Non-portable locking does not require a platform description.

  $ export DUNE_CONFIG__PORTABLE_LOCK_DIR=disabled
  $ (unset DUNE_CONFIG__ARCH; PATH="$PWD" "$dune_bin" build "$autolock")
  $ test -f "$autolock/foo.pkg"
