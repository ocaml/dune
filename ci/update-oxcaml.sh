#!/usr/bin/env bash
set -euo pipefail

repo=$(nix flake prefetch --json github:oxcaml/opam-repository)
root=$(jq -er '.storePath' <<< "$repo")
packages="$root/packages/oxcaml-compiler"
package=$(cd "$packages" && printf '%s\n' oxcaml-compiler.* |
  grep -E '^oxcaml-compiler\.[0-9]+\.[0-9]+\.[0-9]+-ox[0-9]+$' |
  sort -V | tail -1)
version=${package#oxcaml-compiler.}
tag=$(jq -Rsre '
  capture("archive/refs/tags/(?<tag>[a-zA-Z0-9._+-]+)\\.tar\\.gz").tag
' "$packages/$package/opam")
compiler=$(nix flake prefetch --json "github:oxcaml/oxcaml/$tag")

pins=$(jq --argjson repo "$repo" --argjson compiler "$compiler" \
  --arg version "$version" --arg tag "$tag" '
  def pin: {rev: .locked.rev, narHash: .hash};
  .opamRepository = ($repo | pin) |
  .release = ({$version, $tag} + ($compiler | pin))
' nix/oxcaml.json)
printf '%s\n' "$pins" > nix/oxcaml.json
echo "$version"
