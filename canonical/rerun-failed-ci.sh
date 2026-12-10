#!/usr/bin/env bash
# Rerun failed CI jobs for all open, non-draft PRs authored by the current user.
# Usage: ./rerun-failed-ci.sh [--dry-run] [owner]   (owner optional: limit to org/user)
set -euo pipefail

DRY=0
[[ "${1:-}" == "--dry-run" ]] && { DRY=1; shift; }
OWNER="${1:-}"

args=(search prs --author @me --state open --draft=false
      --json repository,number,url --limit 100
      --jq '.[] | "\(.repository.nameWithOwner) \(.number) \(.url)"')
[[ -n "$OWNER" ]] && args+=(--owner "$OWNER")

gh "${args[@]}" | while read -r repo num url; do
  branch_sha=$(gh pr view "$num" -R "$repo" --json headRefOid --jq .headRefOid)
  # Latest failed runs for the PR head commit
  runs=$(gh run list -R "$repo" --commit "$branch_sha" --status failure \
           --json databaseId --jq '.[].databaseId')
  if [[ -z "$runs" ]]; then
    echo "[skip] $url: no failed runs"
    continue
  fi
  for id in $runs; do
    if (( DRY )); then
      echo "[dry-run] $url: would rerun failed jobs of run $id"
    else
      echo "[rerun] $url: run $id"
      gh run rerun "$id" -R "$repo" --failed || echo "  failed to rerun $id"
    fi
  done
done
