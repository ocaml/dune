#!/usr/bin/env bash
# Usage: ci/cygwin-failure.sh check
#        ci/cygwin-failure.sh report RUN...
#
# check: write run=ID to GITHUB_OUTPUT if the previous scheduled run of
# cygwin.yml failed.
# report: open an issue with the errors of the given runs, or comment on the
# one that is already open.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_RUN_ID, GITHUB_OUTPUT.

set -euo pipefail

title="The weekly Cygwin bootstrap is failing"

case "${1:-}" in
  check)
    gh run list --workflow cygwin.yml --event schedule --limit 2 \
      --json databaseId,conclusion |
      jq -r --argjson current "$GITHUB_RUN_ID" '
        map(select(.databaseId != $current))[0]
        | select(.conclusion == "failure")
        | "run=\(.databaseId)"' >> "$GITHUB_OUTPUT"
    ;;
  report)
    shift
    body=$(mktemp)
    echo "The Cygwin bootstrap failed, and failed again when retried." > "$body"
    for run in "$@"; do
      job=$(gh api "repos/$GH_REPO/actions/runs/$run/jobs" --jq '
        .jobs[] | select(.name == "Bootstrap on Cygwin")')
      # Drop the timestamps and colours, and stop at the first error. gh api
      # refuses to print the colours.
      errors=$(curl -fsSL -H "Authorization: Bearer $GH_TOKEN" \
        "$(jq -r .url <<<"$job")/logs" |
        sed -E 's/^[^ ]+Z //; s/\x1b\[[0-9;]*m//g; s/\r$//' |
        sed -n '1,/^##\[error\]/p' | tail -n 30)
      jq -r '"\n[\(.started_at)](\(.html_url)):\n"' <<<"$job" >> "$body"
      printf '~~~~\n%s\n~~~~\n' "$errors" >> "$body"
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
    echo "Usage: ci/cygwin-failure.sh check|report RUN..." >&2
    exit 1
    ;;
esac
