#!/usr/bin/env bash
# Rerun failed CI jobs for all open, non-draft PRs authored by the current user.
# Uses the gh CLI for operations
# Usage: ./rerun-failed-ci.sh [--dry-run] [owner]   (owner optional: limit to org/user)
set -euo pipefail

WARN_THRESHOLD="${WARN_THRESHOLD:-3}"   # warn when a run has been attempted more than this many times
# Hard limit: once a run has been rerun ERROR_THRESHOLD times, stop rerunning it
# (it is likely failing for a real reason, not a flake). Counts reruns only, so
# run_attempt 1 (the original run) does not count. Contrast with WARN_THRESHOLD,
# which only prints a warning but still reruns.
ERROR_THRESHOLD="${ERROR_THRESHOLD:-5}"
DRY=0
[[ "${1:-}" == "--dry-run" ]] && { DRY=1; shift; }
OWNER="${1:-}"

args=(search prs --author @me --state open --draft=false
      --json repository,number,url --limit 100
      --jq '.[] | "\(.repository.nameWithOwner) \(.number) \(.url)"')
[[ -n "$OWNER" ]] && args+=(--owner "$OWNER")

RERUN=0; MAXED=0; WARNED=0; SKIPPED=0; FAILED=0; WOULD=0

while read -r repo num url; do
  branch_sha=$(gh pr view "$num" -R "$repo" --json headRefOid --jq .headRefOid)
  # Latest failed runs for the PR head commit
  runs=$(gh run list -R "$repo" --commit "$branch_sha" --status failure \
           --json databaseId --jq '.[].databaseId')
  if [[ -z "$runs" ]]; then
    echo "[skip] $url: no failed runs"
    SKIPPED=$((SKIPPED+1))
    continue
  fi
  while read -r id; do
    attempt=$(gh api "repos/$repo/actions/runs/$id" --jq .run_attempt 2>/dev/null || echo 0)
    if (( attempt > WARN_THRESHOLD )); then
      echo "[WARN] $url: run $id has failed $attempt times (> $WARN_THRESHOLD)" >&2
      WARNED=$((WARNED+1))
    fi
    # run_attempt 1 is the original run, so reruns so far = attempt - 1
    if (( attempt - 1 >= ERROR_THRESHOLD )); then
      echo "[max] $url: run $id already rerun $((attempt-1)) times (>= $ERROR_THRESHOLD), not rerunning"
      MAXED=$((MAXED+1))
      continue
    fi
    if (( DRY )); then
      echo "[dry-run] $url: would rerun failed jobs of run $id"
      WOULD=$((WOULD+1))
    else
      echo "[rerun] $url: run $id"
      if gh run rerun "$id" -R "$repo" --failed; then
        RERUN=$((RERUN+1))
      else
        echo "  failed to rerun $id"
        FAILED=$((FAILED+1))
      fi
    fi
  done <<< "$runs"
done < <(gh "${args[@]}")

echo "---- Summary ----"
echo "Runs with > $WARN_THRESHOLD attempts: $WARNED"
echo "Runs skipped (>= $ERROR_THRESHOLD reruns): $MAXED"
echo "PRs skipped (no failed runs): $SKIPPED"
if (( DRY )); then
  echo "Runs that would be rerun:     $WOULD"
else
  echo "Runs rerun:                   $RERUN"
  echo "Rerun errors:                 $FAILED"
fi
