#!/usr/bin/env bash

# dummy implementation of just enough git to be able to create a lock file

# we need access to the real git binary, so we expect the env to have a
# REAL_GIT variable pointing to the actual git
REAL_GIT=${REAL_GIT:-false}

# Deterministic empty commit written into the rev-store ODB on fetch.
EMPTY_TREE=4b825dc642cb6eb9a060e54bf8d69288fbee4904
FAKE_COMMIT=e12854ec52866021a2508c3c3aa2a5d836592542

case $1 in
  ls-remote)
    # hardcoded output, just HEAD pointing to a revision
    echo "$FAKE_COMMIT        HEAD"
    ;;
  fetch)
    # Write a real empty tree and deterministic commit into the rev-store ODB
    # so in-process libgit2 lookups succeed without network access.
    $REAL_GIT hash-object -t tree -w --stdin < /dev/null > /dev/null || exit $?
    printf 'tree %s\nauthor fake <fake@example.com> 0 +0000\ncommitter fake <fake@example.com> 0 +0000\n\nfake commit\n' "$EMPTY_TREE" \
      | $REAL_GIT hash-object -t commit -w --stdin > /dev/null || exit $?
    exit 0
    ;;
  *)
    # unsupported, exit out
    echo "Unsupported command:" "$@" >&2
    exit 2
    ;;
esac
