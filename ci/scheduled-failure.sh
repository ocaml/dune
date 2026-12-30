#!/usr/bin/env bash
# Usage: ci/scheduled-failure.sh check WORKFLOW
#        ci/scheduled-failure.sh report TITLE RUN...
#        ci/scheduled-failure.sh report-each PREFIX RUN...
#
# check: if the previous scheduled run of WORKFLOW failed, write run=ID and
# failed=NAMES to GITHUB_OUTPUT, where NAMES are the names of the jobs that
# failed in the workflows that it called, separated by spaces.
# report: open an issue called TITLE with the errors of the given runs, or
# comment on the one that is already open.
# report-each: the same for each job that failed in this run, in an issue of
# its own called "PREFIX NAME", with the errors of that job only. NAME leaves
# out the job that called its workflow.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_RUN_ID, GITHUB_OUTPUT.

set -euo pipefail

# report TITLE NAME RUN...: the errors of the failed jobs of the runs, or only
# of the ones called NAME if it is not empty.
report() {
  local title=$1 name=$2
  shift 2
  local body
  body=$(mktemp)
  echo "This failed twice in a row." > "$body"
  local run jobs job errors issue
  for run in "$@"; do
    jobs=$(gh api "repos/$GH_REPO/actions/runs/$run/jobs" |
      jq -c --arg name "$name" '
        .jobs[]
        | select(.conclusion == "failure" and ($name == "" or .name == $name))')
    [ -n "$jobs" ] || continue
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
}

case "${1:-}" in
  check)
    run=$(gh run list --workflow "$2" --event schedule --limit 2 \
      --json databaseId,conclusion |
      jq -r --argjson current "$GITHUB_RUN_ID" '
        map(select(.databaseId != $current))[0]
        | select(.conclusion == "failure")
        | .databaseId')
    if [ -n "$run" ]; then
      failed=$(gh api "repos/$GH_REPO/actions/runs/$run/jobs" |
        jq -r '[.jobs[] | select(.conclusion == "failure") | .name
          | select(contains(" / ")) | sub("^.* / "; "")] | join(" ")')
      {
        echo "run=$run"
        echo "failed=$failed"
      } >> "$GITHUB_OUTPUT"
    fi
    ;;
  report)
    title=$2
    shift 2
    report "$title" "" "$@"
    ;;
  report-each)
    prefix=$2
    shift 2
    mapfile -t names < <(
      gh api "repos/$GH_REPO/actions/runs/$GITHUB_RUN_ID/jobs" |
        jq -r '.jobs[] | select(.conclusion == "failure") | .name')
    for name in "${names[@]}"; do
      report "$prefix ${name##* / }" "$name" "$@"
    done
    ;;
  *)
    echo "Usage: ci/scheduled-failure.sh check WORKFLOW" >&2
    echo "       ci/scheduled-failure.sh report TITLE RUN..." >&2
    echo "       ci/scheduled-failure.sh report-each PREFIX RUN..." >&2
    exit 1
    ;;
esac
