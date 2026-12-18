#!/usr/bin/env bash
set -uo pipefail
cd "$(dirname "$0")/.." || exit 2
log_dir=${COXY_LOG_DIR:-logs}
mkdir -p "$log_dir"
./scripts/check-env.sh || exit 2
jobs=${COXY_JOBS:-1}
[[ "$jobs" =~ ^[1-9][0-9]*$ ]] || exit 2
summary="$log_dir/test-summary.tsv"
printf 'suite\tresult\tlog\n' > "$summary"
failures=0
while IFS= read -r suite; do
  [[ -n "$suite" ]] || continue
  log="$log_dir/test-$suite.log"
  printf '\n=== Test %s ===\n' "$suite"
  if cabal test "$suite" --enable-tests --test-show-details=direct -j"$jobs" 2>&1 | tee "$log"; then
    printf '%s\tPASS\t%s\n' "$suite" "$log" >> "$summary"
  else
    printf '%s\tFAIL\t%s\n' "$suite" "$log" >> "$summary"
    failures=$((failures+1))
  fi
done < scripts/test-targets.txt
cat "$summary"
((failures == 0))
