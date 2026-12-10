#!/usr/bin/env bash
# Usage: ci/delete-caches.sh PREFIX
#
# Delete the GitHub Actions cache entries of GITHUB_REF whose key starts
# with PREFIX (up to 100 of them). A failed deletion is reported as a
# warning and does not stop the others.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_REF.

set -euo pipefail

prefix=$1

gh cache list --ref "$GITHUB_REF" --key "$prefix" --limit 100 \
  --json id,key,sizeInBytes \
  --jq '.[] | [.id, .key, .sizeInBytes] | @tsv' |
while IFS=$'\t' read -r id key size; do
  echo "Deleting $key ($size bytes)"
  gh cache delete "$id" \
    || echo "::warning::Failed to delete cache $id ($key)"
done
