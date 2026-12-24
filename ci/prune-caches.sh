#!/usr/bin/env bash
# Usage: ci/prune-caches.sh
#
# Delete the GitHub Actions cache entries that this run of the main workflow
# no longer uses: every entry outside refs/heads/main, and every entry on
# main that was neither created nor accessed since the first attempt of this
# run started (less MARGIN_SECONDS, for clock skew) and was last accessed
# more than GRACE_SECONDS ago. Then append a table of the remaining entries
# to GITHUB_STEP_SUMMARY, and warn if what remains is at least 90% of
# BUDGET_BYTES. Core Dune cache snapshots instead retain only the two
# newest main entries across compatibility partitions (about 1.1 GiB total
# in the measured workload). This also retains a fallback if core fails.
# Caches of the opam dependencies retain only the newest main entry for each
# system and compiler, and the Nix Git cache only its newest main entry.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_RUN_ID, GITHUB_STEP_SUMMARY,
# MARGIN_SECONDS, GRACE_SECONDS, BUDGET_BYTES.

set -euo pipefail

# Use the first attempt: re-running failed jobs resets run_started_at, but
# the jobs that already succeeded keep their results without touching their
# entries again.
started=$(gh api \
  "repos/$GH_REPO/actions/runs/$GITHUB_RUN_ID/attempts/1" \
  -q .run_started_at)
cutoff=$(( $(date -d "$started" +%s) - MARGIN_SECONDS ))
grace=$(( $(date +%s) - GRACE_SECONDS ))
echo "First attempt started at $started."
echo "Keeping main entries used since $(date -ud "@$cutoff" -Is)"
echo "or last accessed after $(date -ud "@$grace" -Is)."
caches=$(gh cache list --limit 1000 \
  --json id,key,ref,sizeInBytes,createdAt,lastAccessedAt)
total=$(jq '[.[].sizeInBytes] | add // 0' <<<"$caches")
doomed=$(jq -r --argjson cutoff "$cutoff" --argjson grace "$grace" '
  def ts: sub("\\.[0-9]+"; "") | fromdateiso8601;
  def core: .key | startswith("dune-core-v1-");
  def deps: .key | startswith("opam-deps-");
  def git: .key | startswith("nix-git-");
  (map(select(.ref == "refs/heads/main" and core))
   | sort_by(.createdAt) | reverse | .[:2] | map(.id)) as $core_kept
  | (map(select(.ref == "refs/heads/main" and deps))
     | group_by(.key | sub("-[0-9a-f]{40}$"; ""))
     | map(max_by(.createdAt) | .id)) as $deps_kept
  | (map(select(.ref == "refs/heads/main" and git))
     | max_by(.createdAt) | .id) as $git_kept
  | .[]
  | select(.ref != "refs/heads/main"
           or (if core then
                 .id as $id | $core_kept | index($id) | not
               elif deps then
                 .id as $id | $deps_kept | index($id) | not
               elif git then
                 .id != $git_kept
               else
                 (.createdAt | ts) < $cutoff
                 and (.lastAccessedAt | ts) < $cutoff
                 and (.lastAccessedAt | ts) < $grace
               end))
  | [.id, .sizeInBytes, .key, .ref, .createdAt, .lastAccessedAt]
  | @tsv' <<<"$caches")
freed=0
deleted=()
while IFS=$'\t' read -r id size key ref created accessed; do
  [ -n "$id" ] || continue
  echo "Deleting $key"
  echo "  ref=$ref size=$size created=$created"
  echo "  last-accessed=$accessed"
  if gh cache delete "$id"; then
    freed=$((freed + size))
    deleted+=("$id")
  else
    echo "::warning::Failed to delete cache $id ($key)"
  fi
done <<<"$doomed"
echo "Freed: $freed bytes ($((freed / 1048576)) MiB)"
left=$((total - freed))
echo "Remaining: $left bytes ($((left / 1048576)) MiB)"
if [ $((left * 10)) -ge $((BUDGET_BYTES * 9)) ]; then
  echo "::warning::Caches use $left bytes, at least 90% of the $BUDGET_BYTES byte budget"
fi
deleted_ids=$(printf '%s\n' "${deleted[@]}" | jq -s .)
jq -r --argjson deleted "$deleted_ids" '
  def mib: . / 1048576 | floor;
  def cell: tostring | gsub("\\|"; "\\|");
  map(select(.id as $id | $deleted | index($id) | not))
  | sort_by(-.sizeInBytes)
  | "### Remaining caches",
    "",
    "| Key | Ref | Size (MiB) | Last accessed |",
    "| --- | --- | ---: | --- |",
    (.[] | "| \(.key | cell) | \(.ref | cell)"
           + " | \(.sizeInBytes | mib)"
           + " | \(.lastAccessedAt | cell) |"),
    "| **Total** | | **\(map(.sizeInBytes) | add // 0 | mib)** | |"
' <<<"$caches" >> "$GITHUB_STEP_SUMMARY"
