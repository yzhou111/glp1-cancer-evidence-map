#!/usr/bin/env bash
# Rebuild site labels from existing XML, without API calls or replacing old runs.
# Usage: bash reclassify_sites.sh OUTPUT_DIRECTORY PREVIOUS_RUN_DIRECTORY
set -euo pipefail
cd "$(dirname "$0")"
[[ $# -eq 2 ]] || { echo "Usage: bash reclassify_sites.sh OUTPUT_DIRECTORY PREVIOUS_RUN_DIRECTORY" >&2; exit 1; }
[[ -d "$1/cache" && -f "$2/selected_pmids.txt" && -f "$2/manifest.json" ]] || {
  echo "Missing cache or prior run metadata" >&2; exit 1;
}
run=$(mktemp -d "$1/runs/site-v2-$(date -u +%Y%m%dT%H%M%SZ)-XXXXXX")
for name in selected_pmids.txt manifest.json query.txt esearch.json all_search_pmids.txt; do
  if [[ -f "$2/$name" ]]; then cp "$2/$name" "$run/$name"; fi
done
printf '%s\n' "$2" > "$run/reclassified_from.txt"
Rscript scripts/build.R "$1" "$run" 2>&1 | tee "$run/build.log"
Rscript -e 'writeLines(capture.output(sessionInfo()), commandArgs(TRUE)[1])' "$run/reclassification-session.txt"
echo "New output: $run"
echo "Search snapshot and prior results are preserved. No API requests were made."
