#!/usr/bin/env bash
# Usage: ci/nix-cache.sh key SHELL
#        ci/nix-cache.sh export SHELL DEST LIMIT_MB
#
# key: print the key of the GitHub Actions cache entry for the dev shell
# SHELL. It changes whenever the shell does.
#
# export: build the dev shell SHELL and write to DEST a file:// binary cache
# holding the store paths of its closure that neither cache.nixos.org nor the
# flake's extra substituters serve. Fail if DEST ends up larger than LIMIT_MB,
# and warn from 90% of it. The limit applies to the pruned DEST only: the full
# closure is copied to DEST first, so the peak disk use is the closure's size.
#
# A lookup error that Nix reports (e.g. an unreachable host or a server
# error) fails the export, so it is not taken for a miss. Nix's HTTP binary
# cache store treats 403 and similar responses as a missing path, though,
# so an authentication problem looks like a miss. As a guard against that,
# the export fails if cache.nixos.org serves under 20% of the closure: it
# serves about 40% of the rocq and ox closures, and the flake's substituter
# most of the rest.
#
# Run from the repository root, so that flake.nix can be read.

set -euo pipefail

usage() {
  sed -n '2,3s/^# //p' "$0" >&2
  exit 2
}

case $#-${1-} in
  2-key)
    drv=$(nix eval --raw ".#devShells.x86_64-linux.$2.drvPath")
    echo "$drv" >&2
    hash=${drv#/nix/store/}
    echo "nix-$RUNNER_OS-$2--bin1-${hash:0:32}"
    exit
    ;;
  4-export) ;;
  *) usage ;;
esac

shell=$2
dest=$3
limit_mb=$4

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

profile=$tmp/profile
nix develop ".#$shell" --profile "$profile" -c true
closure=$(nix path-info -r "$profile")
mapfile -t paths <<< "$closure"
echo "The closure has ${#paths[@]} paths."

# A path missing from a substituter comes back as null, and nix path-info
# still succeeds (its "don't know how to build" message is dropped). Also
# check that every path was answered.
: > "$tmp/served"
for url in "${substituters[@]}"; do
  if ! nix path-info --store "$url" --json --json-format 2 "${paths[@]}" \
    > "$tmp/info.json" 2> "$tmp/err"; then
    cat "$tmp/err" >&2
    echo "::error::Failed to query $url"
    exit 1
  fi
  answered=$(jq '.info | length' "$tmp/info.json")
  if [ "$answered" -ne "${#paths[@]}" ]; then
    echo "::error::$url answered for $answered of ${#paths[@]} paths"
    exit 1
  fi
  served=$(jq '[.info[] | select(. != null)] | length' "$tmp/info.json")
  echo "$url serves $served paths."
  if [ "$url" = https://cache.nixos.org ] &&
    [ $((served * 5)) -lt "${#paths[@]}" ]; then
    echo "::error::$url serves under 20% of the closure"
    exit 1
  fi
  jq -r '.info | to_entries[] | select(.value != null) | .key[0:32]' \
    "$tmp/info.json" >> "$tmp/served"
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
