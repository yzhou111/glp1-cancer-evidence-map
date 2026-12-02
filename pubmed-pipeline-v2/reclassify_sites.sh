#!/usr/bin/env bash
# Compatibility entry point: use the revised rules and report generator.
set -euo pipefail
exec bash "$(dirname "$0")/rerun_rules.sh" "$@"
