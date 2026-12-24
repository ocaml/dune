#!/usr/bin/env bash
# Usage: ci/push-benchmarks.sh
#
# Replace the gh-pages branch of origin with a single commit of the local one,
# if there is one. Its data.js holds all the results, so the history would only
# add another copy of that file for every run.

set -euo pipefail

if git rev-parse --verify --quiet refs/heads/gh-pages; then
  commit=$(git -c user.name=github-action-benchmark -c user.email=github@users.noreply.github.com \
    commit-tree 'gh-pages^{tree}' -m "Benchmark results up to $(git rev-parse HEAD)")
  git push --force origin "$commit:refs/heads/gh-pages"
fi
