#!/usr/bin/env bash
# Usage: ci/release-binaries.sh TAG DIR
#
# Attach the Dune and dune-monitor binaries DIR/PACKAGE-TARGET/PACKAGE[.exe] to
# the GitHub release of TAG, one archive for each (a zip for Windows), together
# with their checksums. The attestation of each binary must be for this commit.
# Running it again replaces the files.
#
# Environment: GH_TOKEN, GITHUB_REPOSITORY, GITHUB_SHA.

set -euo pipefail

tag=$1
dir=$2

time=$(git show --no-patch --format=%ct "$GITHUB_SHA")
out=$(mktemp -d)
shopt -s nullglob
for binary in "$dir"/*/dune "$dir"/*/dune.exe "$dir"/*/dune-monitor; do
  package=$(basename "$binary" .exe)
  artifact=$(basename "$(dirname "$binary")")
  name=$package-$tag-${artifact#"$package"-}
  gh attestation verify "$binary" \
    --repo "$GITHUB_REPOSITORY" --source-digest "$GITHUB_SHA"
  mkdir "$out/$name"
  install -m 644 LICENSE.md "$out/$name"
  install -m 755 "$binary" "$out/$name"
  # Archives of the same binary are identical.
  if [ -e "$out/$name/dune.exe" ]; then
    find "$out/$name" -exec touch --date="@$time" {} +
    (cd "$out" && find "$name" | LC_ALL=C sort |
      TZ=UTC zip -9qX "$name.zip" -@)
  else
    tar -C "$out" --sort=name --owner=0 --group=0 --numeric-owner \
      --mtime="@$time" -c "$name" | gzip -9n > "$out/$name.tar.gz"
  fi
done

cd "$out"
archives=(*.tar.gz *.zip)
if [ ${#archives[@]} = 0 ]; then
  echo "::error::There are no binaries to attach."
  exit 1
fi
sha256sum "${archives[@]}" | tee SHA256SUMS
gh release upload "$tag" "${archives[@]}" SHA256SUMS \
  --clobber --repo "$GITHUB_REPOSITORY"
