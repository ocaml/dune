#!/usr/bin/env bash
# Usage: ci/core-cache.sh setup|trim
#        ci/core-cache.sh pack|unpack ARCHIVE
#
# Set up and trim the Dune cache of the core tests in the nix-test job and the
# macOS build job of workflow.yml.in, and of the OxCaml tests. Pass that of
# nix-test to the other nix-shard jobs along with the bootstrapped Dune.

set -euo pipefail

enable_cache() {
  db=$(cd "$GITHUB_WORKSPACE/.." && pwd -P)/dune-core-cache/db
  mkdir -p "$db" "$HOME/.cache/dune" "$HOME/.config/dune" _build
  ln -s "$db" "$HOME/.cache/dune/db"
  probe=$(mktemp "$db/probe.XXXXXX")
  ln "$probe" _build/.cache-hardlink-probe
  rm "$probe" _build/.cache-hardlink-probe
  # User config is ignored inside Dune tests. Do not export cache
  # settings or relocate _build: cram tests must keep their defaults.
  printf '%s\n' '(lang dune 3.0)' '(cache enabled)' \
    '(cache-storage-mode hardlink)' > "$HOME/.config/dune/config"
}

case ${1-} in
  setup)
    enable_cache
    {
      echo "db=$db"
      echo "key=$PREFIX$REVISION"
      echo "prefix=$PREFIX"
    } >> "$GITHUB_OUTPUT"
    ;;

  trim)
    ./dune.exe cache trim --size=0B
    db=$(realpath "$HOME/.cache/dune/db")
    size=$(du -sm "$db" | cut -f1)
    echo "Core Dune cache: $size MiB before compression."
    if [ "$size" -gt 2500 ]; then
      echo '::warning::Core Dune cache exceeds 2500 MiB; skipping save.'
    elif [ -z "$(find "$db/files" -type f -links +1 -print -quit)" ]; then
      echo '::warning::No linked Dune artifacts survived trimming; skipping save.'
    else
      echo 'save=true' >> "$GITHUB_OUTPUT"
    fi
    ;;

  pack)
    # The shards do not need the results of the core tests.
    ./_boot/dune.exe clean _build/default/test
    ./_boot/dune.exe cache trim --size=0B
    tar -P -c _boot/dune.exe ../dune-core-cache/db | zstd -T0 -q -o "$2"
    ;;

  unpack)
    enable_cache
    zstd -d -c "$2" | tar -P -x
    ;;

  *)
    echo "Usage: ci/core-cache.sh setup|trim|pack|unpack" >&2
    exit 2
    ;;
esac
