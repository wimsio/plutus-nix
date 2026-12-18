#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p logs
# Only compiler and solver diagnostic lines. No environment dumps or wallet/config reads.
{ for f in logs/compile-summary.tsv logs/test-summary.tsv; do [[ ! -f "$f" ]] || { printf '\n=== %s ===\n' "$f"; cat "$f"; }; done
  for f in logs/build-*.log logs/export-*.log logs/test-*.log logs/plutus-smoke.log; do
    [[ -f "$f" ]] || continue
    if grep -qiE 'error:|Error:|\bFAIL\b|Could not resolve dependencies|Could not find module' "$f"; then
      printf '\n=== %s ===\n' "$f"
      grep -in -B 3 -A 12 -E 'error:|Error:|\bFAIL\b|Could not resolve dependencies|Could not find module' "$f" || true
    fi
  done
} > logs/diagnostics.txt
printf 'Review logs/diagnostics.txt before sharing.\n'
