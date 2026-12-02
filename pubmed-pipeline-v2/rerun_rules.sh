#!/usr/bin/env bash
# Reapply revised rules to the SAME search snapshot, without API requests.
# Usage: bash rerun_rules.sh OUTPUT_DIRECTORY PREVIOUS_RUN_DIRECTORY
set -euo pipefail
cd "$(dirname "$0")"
[[ $# -eq 2 ]] || { echo "Usage: bash rerun_rules.sh OUTPUT_DIRECTORY PREVIOUS_RUN_DIRECTORY" >&2; exit 1; }
[[ -d "$1/cache" && -f "$2/selected_pmids.txt" && -f "$2/manifest.json" ]] || {
  echo "Missing prior run metadata or XML cache" >&2; exit 1;
}
mkdir -p "$1/runs"
run=$(mktemp -d "$1/runs/rules-v3-$(date -u +%Y%m%dT%H%M%SZ)-XXXXXX")
for name in selected_pmids.txt manifest.json query.txt esearch.json all_search_pmids.txt; do
  if [[ -f "$2/$name" ]]; then cp "$2/$name" "$run/$name"; fi
done
printf '%s\n' "$2" > "$run/reclassified_from.txt"
echo "New run: $run"
Rscript scripts/build.R "$1" "$run" 2>&1 | tee "$run/build.log"
Rscript scripts/check_data.R "$run" "$2" 2>&1 | tee "$run/check.log"
echo "Finished: $run"
echo "Report: RUN_NOTES_UPDATED.qmd"
echo "To render: quarto render RUN_NOTES_UPDATED.qmd --to pdf"
