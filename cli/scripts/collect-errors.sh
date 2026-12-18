#!/usr/bin/env bash
set -euo pipefail
umask 077
cd "$(dirname "$0")/.."
log_dir=${1:-${COXY_LOG_DIR:-logs}}
mkdir -p "$log_dir"
# Compiler/solver diagnostics only; never dump environment or read wallet files.
# Reports are local, not automatically uploaded. Review before sharing.
{ for f in "$log_dir"/stages.tsv "$log_dir"/result "$log_dir"/compile-summary.tsv "$log_dir"/test-summary.tsv; do
    [[ ! -f "$f" ]] || { printf '\n=== %s ===\n' "$f"; cat "$f"; }
  done
  for f in "$log_dir"/build-*.log "$log_dir"/export-*.log "$log_dir"/test-*.log "$log_dir"/plutus-smoke.log "$log_dir"/stage-*.log "$log_dir"/nix-session.log; do
    [[ -f "$f" ]] || continue
    if grep -qiE 'error:|\bFAIL\b|Could not resolve dependencies|Could not find module|ignored.*substituter|not a trusted user|Permission denied|No space left' "$f"; then
      printf '\n=== %s ===\n' "$f"
      grep -inE 'error:|\bFAIL\b|Could not resolve dependencies|Could not find module|ignored.*substituter|not a trusted user|Permission denied|No space left' "$f" || true
    fi
  done
} > "$log_dir/diagnostics.txt"
printf 'Review %s/diagnostics.txt before sharing.\n' "$log_dir"
