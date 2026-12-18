#!/usr/bin/env bash
# Continue after a contract failure; do not delete caches or update dependencies.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 2
mkdir -p logs artifacts
./scripts/check-env.sh | tee logs/environment.log || exit 2
jobs=${COXY_JOBS:-1}
[[ "$jobs" =~ ^[1-9][0-9]*$ ]] || { echo 'COXY_JOBS must be a positive integer'; exit 2; }
# Each run gets its own output directory so stale artifacts cannot be mistaken for fresh ones.
run_dir="artifacts/run-$(date -u +%Y%m%dT%H%M%S)-$$"
mkdir -p "$run_dir"
summary=logs/compile-summary.tsv
printf 'target\tbuild\tdecode_export\tlog\n' > "$summary"
failures=0
# First, compile and execute a tiny Plinth script to catch environment issues.
if cabal run exe:plutus-smoke -j"$jobs" 2>&1 | tee logs/plutus-smoke.log; then
  printf 'plutus-smoke\tPASS\tPASS\tlogs/plutus-smoke.log\n' >> "$summary"
else
  printf 'plutus-smoke\tFAIL\tSKIP\tlogs/plutus-smoke.log\n' >> "$summary"
  echo 'Compiler smoke failed; fix this before compiling contracts.'
  exit 1
fi
for helper in coxy-plutus-nix split-common teaching; do
  printf '\n=== Library %s ===\n' "$helper"
  log="logs/build-$helper.log"
  if cabal build "lib:$helper" -j"$jobs" 2>&1 | tee "$log"; then
    printf '%s\tPASS\tN/A\t%s\n' "$helper" "$log" >> "$summary"
  else
    printf '%s\tFAIL\tSKIP\t%s\n' "$helper" "$log" >> "$summary"
    failures=$((failures+1))
  fi
done
while IFS= read -r target; do
  [[ -n "$target" ]] || continue
  log="logs/build-$target.log"
  printf '\n=== Contract target %s ===\n' "$target"
  if cabal build "exe:compile-$target" -j"$jobs" 2>&1 | tee "$log"; then
    # cabal list-bin gives executable path from exact build plan; no redundant solver run.
    exportlog="logs/export-$target.log"
    : > "$exportlog"
    if exe=$(cabal list-bin "exe:compile-$target" 2>>"$exportlog") && [[ -x "$exe" ]] && "$exe" "$run_dir" 2>&1 | tee -a "$exportlog"; then
      outcome=PASS
      [[ "$target" != starter ]] || outcome=PASS_DECODE_ONLY
      printf '%s\tPASS\t%s\t%s\n' "$target" "$outcome" "$exportlog" >> "$summary"
    else
      printf '%s\tPASS\tFAIL\tlogs/export-%s.log\n' "$target" "$target" >> "$summary"
      failures=$((failures+1))
    fi
  else
    printf '%s\tFAIL\tSKIP\t%s\n' "$target" "$log" >> "$summary"
    failures=$((failures+1))
  fi
done < scripts/targets.txt
printf '\n=== Summary ===\n'
cat "$summary"
printf 'Artifacts: %s\nFailures: %s\n' "$run_dir" "$failures"
((failures == 0))
