#!/usr/bin/env bash
# Usage: ci/scheduled-failure.sh check WORKFLOW
#        ci/scheduled-failure.sh report TITLE RUN...
#        ci/scheduled-failure.sh report-each PREFIX RUN...
#        ci/scheduled-failure.sh comment PR
#
# check: if the previous scheduled run of WORKFLOW failed, write run=ID and
# failed=NAMES to GITHUB_OUTPUT, where NAMES are the names of the jobs that
# failed in the workflows that it called, separated by spaces.
# report: open an issue called TITLE with the errors of the given runs, or
# comment on the one that is already open.
# report-each: the same for each job that failed in this run, in an issue of
# its own called "PREFIX NAME", with the errors of that job only. NAME leaves
# out the job that called its workflow.
# comment: comment on the pull request PR with the errors of this run.
#
# Environment: GH_TOKEN, GH_REPO, GITHUB_RUN_ID, GITHUB_OUTPUT.

set -euo pipefail

# errors NAME RUN...: print the errors of the failed jobs of the runs, or only
# of the ones called NAME if it is not empty.
errors() {
  local name=$1
  shift
  local run jobs job log sha errors
  for run in "$@"; do
    jobs=$(gh api "repos/$GH_REPO/actions/runs/$run/jobs" |
      jq -c --arg name "$name" '
        .jobs[]
        | select(.conclusion == "failure" and ($name == "" or .name == $name))')
    [ -n "$jobs" ] || continue
    while read -r job; do
      # Drop the timestamps and colours. gh api refuses to print the colours.
      log=$(curl -fsSL -H "Authorization: Bearer $GH_TOKEN" \
        "$(jq -r .url <<<"$job")/logs" |
        sed -E 's/^[^ ]+Z //; s/\x1b\[[0-9;]*m//g; s/\r$//') || log=
      # The commit that the job built, as its checkout printed it.
      sha=$(grep -A 1 -m 1 'log -1 --format=%H$' <<<"$log" | tail -n 1 |
        grep -E '^[0-9a-f]{40}$') || sha=
      # Stop at the first error. The log may come from the code of a pull
      # request: keep it from closing the block that quotes it, and from
      # making the message too long to post.
      errors=$(sed -n '1,/^##\[error\]/p' <<<"$log" | tail -n 30 |
        sed 's/~~~/~~ ~/g' | cut -c 1-500)
      [ -n "$log" ] || errors="The log is not available."
      jq -r --arg sha "$sha" '
        "\n[\(.name), \(.started_at)](\(.html_url))"
        + (if $sha == "" then "" else ", at \($sha)" end) + ":\n"' <<<"$job"
      printf '~~~~\n%s\n~~~~\n' "$errors"
    done <<<"$jobs"
  done
}

# report TITLE NAME RUN...: open an issue called TITLE with these errors, or
# comment on the one that is already open.
report() {
  local title=$1 name=$2
  shift 2
  local body issue
  body=$(mktemp)
  echo "This failed twice in a row." > "$body"
  errors "$name" "$@" >> "$body"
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
  comment)
    body=$(mktemp)
    echo "The builds that were requested for this pull request failed." \
      > "$body"
    errors "" "$GITHUB_RUN_ID" >> "$body"
    gh pr comment "$2" --body-file "$body"
    ;;
  *)
    echo "Usage: ci/scheduled-failure.sh check WORKFLOW" >&2
    echo "       ci/scheduled-failure.sh report TITLE RUN..." >&2
    echo "       ci/scheduled-failure.sh report-each PREFIX RUN..." >&2
    echo "       ci/scheduled-failure.sh comment PR" >&2
    exit 1
    ;;
esac
