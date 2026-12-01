#!/usr/bin/env bash
# Usage: bash update_data.sh [query_file] [output_directory] [limit]
# limit=0 downloads all matches; a positive limit is ONLY a smoke test.
set -euo pipefail
cd "$(dirname "$0")"
query="${1:-config/query.txt}"
out="${2:-data}"
limit="${3:-0}"
[[ -f "$query" ]] || { echo "Query file not found: $query" >&2; exit 1; }
[[ "$limit" =~ ^[0-9]+$ ]] || { echo "Limit must be a nonnegative integer" >&2; exit 1; }

command -v Rscript >/dev/null || { echo "Rscript is not on PATH" >&2; exit 1; }
mkdir -p "$out/runs"
run=$(mktemp -d "$out/runs/run-$(date -u +%Y%m%dT%H%M%SZ)-XXXXXX")
echo "Run directory: $run"
Rscript scripts/fetch.R "$query" "$out" "$run" "$limit" 2>&1 | tee "$run/fetch.log"
Rscript scripts/build.R "$out" "$run" 2>&1 | tee "$run/build.log"
echo "Finished. See $run/manifest.json and $run/articles.csv"
echo "Review decisions are separate: $out/review.csv"
