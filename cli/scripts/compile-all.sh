#!/usr/bin/env bash
# Continue after a contract failure; do not delete caches or update dependencies.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 2
log_dir=${COXY_LOG_DIR:-logs}
mkdir -p "$log_dir" artifacts
./scripts/check-env.sh | tee "$log_dir/environment.log" || exit 2
jobs=${COXY_JOBS:-1}
[[ "$jobs" =~ ^[1-9][0-9]*$ ]] || { echo 'COXY_JOBS must be a positive integer'; exit 2; }
# Each run gets its own output directory so stale artifacts cannot be mistaken for fresh ones.
run_dir=${COXY_ARTIFACT_DIR:-"artifacts/run-$(date -u +%Y%m%dT%H%M%S)-$$"}
mkdir -p "$(dirname -- "$run_dir")"
mkdir "$run_dir" || exit 2
summary="$log_dir/compile-summary.tsv"
printf 'target\tbuild\tdecode_export\tlog\n' > "$summary"
failures=0
# First, compile and execute a tiny Plinth script to catch environment issues.
if cabal run exe:plutus-smoke -j"$jobs" 2>&1 | tee "$log_dir/plutus-smoke.log"; then
  printf 'plutus-smoke\tPASS\tPASS\t%s\n' "$log_dir/plutus-smoke.log" >> "$summary"
else
  printf 'plutus-smoke\tFAIL\tSKIP\t%s\n' "$log_dir/plutus-smoke.log" >> "$summary"
  echo 'Compiler smoke failed; fix this before compiling contracts.'
  exit 1
fi
for helper in coxy-plutus-nix split-common teaching; do
  printf '\n=== Library %s ===\n' "$helper"
  log="$log_dir/build-$helper.log"
  if cabal build "lib:$helper" -j"$jobs" 2>&1 | tee "$log"; then
    printf '%s\tPASS\tN/A\t%s\n' "$helper" "$log" >> "$summary"
  else
    printf '%s\tFAIL\tSKIP\t%s\n' "$helper" "$log" >> "$summary"
    failures=$((failures+1))
  fi
done
while IFS= read -r target; do
  [[ -n "$target" ]] || continue
  log="$log_dir/build-$target.log"
  printf '\n=== Contract target %s ===\n' "$target"
  if cabal build "exe:compile-$target" -j"$jobs" 2>&1 | tee "$log"; then
    # cabal list-bin gives executable path from exact build plan; no redundant solver run.
    exportlog="$log_dir/export-$target.log"
    : > "$exportlog"
    if exe=$(cabal list-bin "exe:compile-$target" 2>>"$exportlog") && [[ -x "$exe" ]] && "$exe" "$run_dir" 2>&1 | tee -a "$exportlog"; then
      outcome=PASS
      [[ "$target" != starter ]] || outcome=PASS_DECODE_ONLY
      printf '%s\tPASS\t%s\t%s\n' "$target" "$outcome" "$exportlog" >> "$summary"
    else
      printf '%s\tPASS\tFAIL\t%s\n' "$target" "$exportlog" >> "$summary"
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
