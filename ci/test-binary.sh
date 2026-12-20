#!/usr/bin/env bash
# Usage: ci/test-binary.sh DIR
#
# Verify the attestation of the Dune binary in the artifact DIR, then create a
# project with it and, except on Windows, build and run the project. Package
# management installs OCaml, which does not work on Windows yet
# (https://github.com/ocaml/dune/issues/11161).

set -euo pipefail

dune=$(echo "$PWD/$1"/dune*)
gh attestation verify "$dune" --repo "$GITHUB_REPOSITORY" \
  --bundle "$1/attestation.json"
chmod +x "$dune"
"$dune" --version

cd "$(mktemp -d)"
"$dune" init project hello
cd hello
if [ "$RUNNER_OS" != Windows ]; then
  "$dune" pkg lock
  "$dune" build
  [ "$("$dune" exec hello)" = "Hello, World!" ]
fi
