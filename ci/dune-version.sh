#!/usr/bin/env bash
# Usage: ci/dune-version.sh
#
# Print the version of Dune that the repository develops, such as 3.26.0. It
# is the latest version of the RPC protocol, as the releases share their
# number with it.
#
# Run from the repository root.

set -euo pipefail

version=$(sed -n 's/^  let latest = \([0-9]*\), \([0-9]*\).*/\1.\2.0/p' \
  otherlibs/dune-rpc/types.ml)
if [[ ! $version =~ ^[0-9]+\.[0-9]+\.0$ ]]; then
  echo "No version in otherlibs/dune-rpc/types.ml" >&2
  exit 1
fi
echo "$version"
