#!/usr/bin/env bash
# Usage: ci/nix-export-binary-cache.sh PROFILE DEST LIMIT_MB
#
# Write to DEST a file:// binary cache holding the store paths of PROFILE's
# closure that neither cache.nixos.org nor the flake's extra substituters
# serve. Fail if DEST ends up larger than LIMIT_MB, and warn from 90% of it. The limit applies to the
# pruned DEST only: the full closure is copied to DEST first, so the peak
# disk use is the closure's size.
#
# A substituter serves a path if it has a .narinfo file for it. Any answer
# other than found or not found (e.g. an unreachable host, a server error or
# a refused request) fails the script, so it is not taken for a miss. As a
# further guard, the script fails if cache.nixos.org serves under 20% of the
# closure: it serves about 40% of the rocq and ox closures, and the flake's
# substituter most of the rest.
#
# Run from the repository root, so that flake.nix can be read.

set -euo pipefail

profile=$1
dest=$2
limit_mb=$3

# extra-substituters may be missing, a list or a whitespace-separated string.
extra_json=$(nix eval --json --file flake.nix \
  --apply 'flake: flake.nixConfig.extra-substituters or [ ]')
if ! jq -e 'type == "string" or all(.[]; test("\\S"))' \
  <<< "$extra_json" > /dev/null; then
  echo "::error::Empty URL in extra-substituters: $extra_json"
  exit 1
fi
extra=$(jq -r '(if type == "array" then .[] else . end)
  | splits("\\s+") | select(. != "")' <<< "$extra_json")
substituters=(https://cache.nixos.org)
if [ -n "$extra" ]; then
  mapfile -t -O 1 substituters <<< "$extra"
fi
for url in "${substituters[@]}"; do
  # An empty --store would select the local store, which has every path.
  if [[ $url != https://?* ]]; then
    echo "::error::Unexpected substituter URL '$url'"
    exit 1
  fi
done
echo "Substituters: ${substituters[*]}"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

closure=$(nix path-info -r "$profile")
mapfile -t paths <<< "$closure"
echo "The closure has ${#paths[@]} paths."

# Ask with curl instead of nix path-info, which since Nix 2.35 fails if any
# path is missing.
: > "$tmp/served"
for url in "${substituters[@]}"; do
  sed -E "s|^/nix/store/([^-]+)-.*|url = \"$url/\1.narinfo\"\noutput = /dev/null|" \
    <<< "$closure" > "$tmp/requests"
  if ! curl -sS --head --parallel --retry 3 \
    -w '%{http_code} %{url}\n' -K "$tmp/requests" > "$tmp/answers"; then
    echo "::error::Failed to query $url"
    exit 1
  fi
  if grep -vE '^(200|404) ' "$tmp/answers"; then
    echo "::error::Unexpected answer from $url"
    exit 1
  fi
  answered=$(wc -l < "$tmp/answers")
  if [ "$answered" -ne "${#paths[@]}" ]; then
    echo "::error::$url answered for $answered of ${#paths[@]} paths"
    exit 1
  fi
  sed -nE 's|^200 .*/([^/]+)\.narinfo$|\1|p' "$tmp/answers" > "$tmp/hits"
  served=$(wc -l < "$tmp/hits")
  echo "$url serves $served paths."
  if [ "$url" = https://cache.nixos.org ] &&
    [ $((served * 5)) -lt "${#paths[@]}" ]; then
    echo "::error::$url serves under 20% of the closure"
    exit 1
  fi
  cat "$tmp/hits" >> "$tmp/served"
done

# A binary cache only accepts a path whose references it already holds, so
# copy the whole closure, then delete what the substituters serve.
rm -rf "$dest"
nix copy --to "file://$dest?compression=zstd" "$profile"
cd "$dest"
sort -u "$tmp/served" | while read -r hash; do
  rm -f "$hash.narinfo"
done
find . -maxdepth 1 -name '*.narinfo' -exec sed -n 's/^URL: //p' {} + |
  sort > "$tmp/kept-nars"
find nar -type f | sort | comm -23 - "$tmp/kept-nars" |
  while read -r nar; do
    rm "$nar"
  done

echo "Paths no substituter serves:"
find . -maxdepth 1 -name '*.narinfo' \
  -exec sed -n 's/^StorePath: //p' {} + | sort > "$tmp/kept"
if [ -s "$tmp/kept" ]; then
  cat "$tmp/kept"
else
  echo "  (none, the cache only holds nix-cache-info)"
fi
du -sh .
size=$(du -sm . | cut -f1)
if [ "$size" -gt "$limit_mb" ]; then
  echo "::error::Exported cache is $size MB, over the $limit_mb MB limit"
  exit 1
fi
if [ $((size * 10)) -ge $((limit_mb * 9)) ]; then
  echo "::warning::Exported cache is $size MB, at least 90% of the $limit_mb MB limit"
fi
