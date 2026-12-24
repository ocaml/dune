#!/usr/bin/env bash
# Usage: ci/bench-bisect.sh watch|cold|warm GOOD BAD
#
# Find the commit between GOOD and BAD, along BAD's first parents, that slowed
# down a synthetic benchmark of bench.yml. The benchmark project and the Dune
# tree around it are always those of GOOD, so only the dune executable changes.
#
# Needs ocaml, hyperfine and jq. The report goes to GITHUB_STEP_SUMMARY.

set -euo pipefail

# The same dune varies by up to 14% on one GitHub runner.
min_slowdown=1.25

report() {
  echo "$1" | tee -a "${GITHUB_STEP_SUMMARY:-/dev/null}"
}

die() {
  report "
$1" >&2
  exit 1
}

commit() {
  git rev-parse --verify --quiet --end-of-options "$1^{commit}" ||
    die "Not a commit: $1"
}

# Set time to the median time of the commit $1, building it if needed.
measure() {
  local exe=$tmp/$1.exe
  if [ ! -e "$exe" ]; then
    git -C "$tmp/dune" checkout --quiet --detach "$1" &&
      git -C "$tmp/dune" clean -ffdxq &&
      make -C "$tmp/dune" _boot/dune.exe &&
      mv "$tmp/dune/_boot/dune.exe" "$exe" || return
  fi
  cd "$tmp/tree" &&
    git clean -ffdxq &&
    cd bench &&
    ocaml -I +unix unix.cma "$generator.ml" "${size[@]}" synthetic &&
    cd synthetic &&
    dune=$exe timeout 20m hyperfine --show-output \
      --warmup "$warmup" --runs "$runs" --prepare "$prepare" \
      --export-json "$tmp/result.json" "$command" &&
    time=$(jq '.results[0].median * 1000 | round / 1000' "$tmp/result.json")
}

row() {
  report "| [${1::10}]($url/commit/$1) | $2 | $3 |"
}

faster() {
  jq -en "$1 < $2" > /dev/null
}

size=()
prepare=true
# shellcheck disable=SC2016 # hyperfine's shell expands $dune
{
  command='$dune build @all'
  case "${1:-}" in
    watch)
      generator=gen_synthetic_dune_watch
      prepare='$dune build @all'
      command='../run-synthetic-dune-watch.sh $dune'
      warmup=2 runs=10
      ;;
    cold)
      generator=gen_synthetic size=(-n 2000)
      prepare='$dune clean'
      warmup=1 runs=3
      ;;
    warm)
      generator=gen_synthetic size=(-n 2000)
      warmup=2 runs=20
      ;;
    *) die "Unknown benchmark: ${1:-}" ;;
  esac
}

good=$(commit "${2:-}")
bad=$(commit "${3:-}")
git rev-list --first-parent "$bad" | grep -Fx -- "$good" > /dev/null ||
  die "$good is not among the first parents of $bad"

url=https://github.com/${GITHUB_REPOSITORY:-ocaml/dune}
root=$(git rev-parse --show-toplevel)
tmp=$(mktemp -d)
trap 'cd "$root" && rm -rf "$tmp" && git worktree prune' EXIT
git worktree add --quiet --detach "$tmp/tree" "$good"
git worktree add --quiet --detach "$tmp/dune" "$good"

report "| Commit | Median time of $1 (s) | |"
report "| --- | --- | --- |"
measure "$good" || die "Cannot build or benchmark $good"
good_time=$time
row "$good" "$time" "given as good"
measure "$bad" || die "Cannot build or benchmark $bad"
bad_time=$time
row "$bad" "$time" "given as bad"
faster "$good_time * $min_slowdown" "$bad_time" ||
  die "No slowdown to search for: less than a factor of $min_slowdown is noise."
threshold=$(jq -n "($good_time + $bad_time) / 2")

# The first of these commits is good and the last one is bad.
mapfile -t commits < <(git rev-list --first-parent --reverse "$good..$bad")
commits=("$good" "${commits[@]}")
while [ ${#commits[@]} -gt 2 ]; do
  mid=$((${#commits[@]} / 2))
  sha=${commits[mid]}
  if ! measure "$sha"; then
    row "$sha" "" skipped
    commits=("${commits[@]:0:mid}" "${commits[@]:mid+1}")
  elif faster "$time" "$threshold"; then
    row "$sha" "$time" good
    commits=("${commits[@]:mid}")
  else
    row "$sha" "$time" bad
    commits=("${commits[@]:0:mid+1}")
  fi
done

# A wrong answer above leads to two commits that do not differ.
measure "${commits[0]}"
row "${commits[0]}" "$time" "last good, again"
faster "$time" "$threshold" ||
  die "Not reproduced: the measurements are too noisy, run this again."
measure "${commits[1]}"
row "${commits[1]}" "$time" "first bad, again"
faster "$threshold" "$time" ||
  die "Not reproduced: the measurements are too noisy, run this again."

report "
The slowdown comes from this commit, or one of these if some were skipped:
"
report "$(git log --first-parent --format="- [%h]($url/commit/%H) %s, %an" \
  "${commits[0]}..${commits[1]}" |
  sed -E "s|#([0-9]+)|[#\1]($url/pull/\1)|g")"
