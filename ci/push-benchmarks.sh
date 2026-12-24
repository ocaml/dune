#!/usr/bin/env bash
# Usage: ci/push-benchmarks.sh
#
# Replace the gh-pages branch of origin with a single commit of the local one,
# if there is one. Its data.js holds all the results, so the history would only
# add another copy of that file for every run.
#
# The benchmark action starts from scratch if it cannot read data.js. Results
# are only ever added, so refuse to push a smaller file.

set -euo pipefail

data=dev/bench/data.js

if git rev-parse --verify --quiet refs/heads/gh-pages; then
  git fetch --depth=1 origin gh-pages
  old=$(git rev-parse FETCH_HEAD)
  if ! git merge-base --is-ancestor "$old" gh-pages; then
    echo "::error::gh-pages changed while the benchmarks ran"
    exit 1
  fi
  old_size=$(git cat-file -s "$old:$data")
  new_size=$(git cat-file -s "gh-pages:$data")
  if [ "$new_size" -lt "$old_size" ]; then
    echo "::error::$data would shrink from $old_size to $new_size bytes"
    exit 1
  fi
  commit=$(git -c user.name=github-action-benchmark -c user.email=github@users.noreply.github.com \
    commit-tree 'gh-pages^{tree}' -m "Benchmark results up to $(git rev-parse HEAD)")
  git push --force-with-lease="gh-pages:$old" origin "$commit:refs/heads/gh-pages"
fi
