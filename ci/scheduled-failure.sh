#!/usr/bin/env bash
# Usage: ci/scheduled-failure.sh check WORKFLOW
#        ci/scheduled-failure.sh report TITLE RUN...
#
# check: write run=ID to GITHUB_OUTPUT if the previous scheduled run of
# WORKFLOW failed.
# report: open an issue called TITLE with the errors of the given runs, or
# comment on the one that is already open.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_RUN_ID, GITHUB_OUTPUT.

set -euo pipefail

case "${1:-}" in
  check)
    gh run list --workflow "$2" --event schedule --limit 2 \
      --json databaseId,conclusion |
      jq -r --argjson current "$GITHUB_RUN_ID" '
        map(select(.databaseId != $current))[0]
        | select(.conclusion == "failure")
        | "run=\(.databaseId)"' >> "$GITHUB_OUTPUT"
    ;;
  report)
    title=$2
    shift 2
    body=$(mktemp)
    echo "This failed twice in a row." > "$body"
    for run in "$@"; do
      jobs=$(gh api "repos/$GH_REPO/actions/runs/$run/jobs" \
        --jq '.jobs[] | select(.conclusion == "failure")')
      while read -r job; do
        # Drop the timestamps and colours, and stop at the first error. gh api
        # refuses to print the colours.
        errors=$(curl -fsSL -H "Authorization: Bearer $GH_TOKEN" \
          "$(jq -r .url <<<"$job")/logs" |
          sed -E 's/^[^ ]+Z //; s/\x1b\[[0-9;]*m//g; s/\r$//' |
          sed -n '1,/^##\[error\]/p' | tail -n 30)
        jq -r '"\n[\(.name), \(.started_at)](\(.html_url)):\n"' <<<"$job" >> "$body"
        printf '~~~~\n%s\n~~~~\n' "$errors" >> "$body"
      done <<<"$jobs"
    done
    issue=$(gh issue list --state open --search "in:title \"$title\"" \
      --json number --jq '.[0].number // empty')
    if [ -n "$issue" ]; then
      gh issue comment "$issue" --body-file "$body"
    else
      gh issue create --title "$title" --body-file "$body"
    fi
    ;;
  *)
    echo "Usage: ci/scheduled-failure.sh check WORKFLOW | report TITLE RUN..." >&2
    exit 1
    ;;
esac
