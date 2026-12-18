#!/usr/bin/env bash
# Test the CLI without any real Nix installs, Haskell builds or network access.
set -euo pipefail
(( EUID != 0 )) || { echo 'Run the self-test as a normal user.' >&2; exit 2; }
ROOT=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
TMP=$(mktemp -d /tmp/coxy-cli-test.XXXXXXXX)
trap 'rm -rf -- "$TMP"' EXIT
P="$TMP/project with spaces"
mkdir -p "$P"/{nix,src,app,smoke,test,scripts} "$TMP/bin"
cp "$ROOT/plutus" "$ROOT/install.sh" "$ROOT/flake.nix" "$ROOT/flake.lock" "$ROOT/cabal.project" "$ROOT/coxy-plutus-nix.cabal" "$ROOT/LICENSE" "$P/"
cp "$ROOT/nix/shell.nix" "$P/nix/"
cp "$ROOT/scripts/"{check-env.sh,compile-all.sh,test-all.sh,collect-errors.sh,targets.txt,test-targets.txt} "$P/scripts/"
for d in src app smoke test; do printf 'module Dummy where\n' > "$P/$d/Dummy.hs"; done
printf 'synthetic excluded fixture\n' > "$P/.env"
export MOCK_CALLS="$TMP/calls" MOCK_BIN="$TMP/bin"
export PATH="$TMP/bin:$PATH"
cat > "$TMP/bin/nix" <<'MOCK'
#!/usr/bin/env bash
set -euo pipefail
if [[ ${1:-} == --version ]]; then echo 'nix (mock)'; exit 0; fi
if [[ " $* " == *' store ping '* ]]; then exit 0; fi
[[ " $* " == *' --no-update-lock-file '* && " $* " == *' --no-write-lock-file '* ]] || exit 91
while (( $# )); do
  case "$1" in
    path:*'#ghc96') snap=${1#path:}; snap=${snap%#ghc96}; [[ -f "$snap/flake.lock" && -f "$snap/src/Dummy.hs" && ! -e "$snap/.env" && ! -e "$snap/logs" && ! -e "$snap/artifacts" ]] || exit 92 ;;
    --command) shift; [[ ${MOCK_NIX_FAIL:-0} != 1 ]] || { echo 'error: mocked Nix failure'; exit 25; }; exec "$@" ;;
  esac
  shift
done
exit 93
MOCK
cat > "$TMP/bin/ghc" <<'MOCK'
#!/usr/bin/env bash
printf '%s\n' "${MOCK_GHC:-9.6.7}"
MOCK
cat > "$TMP/bin/pkg-config" <<'MOCK'
#!/usr/bin/env bash
[[ ${1:-} != --modversion ]] || echo 1.0.0-mock
MOCK
cat > "$TMP/bin/cabal" <<'MOCK'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$*" >> "$MOCK_CALLS"
case "${1:-} ${2:-}" in
  '--version ') echo 'cabal-install mock';;
  'update ') [[ ${MOCK_UPDATE_FAIL:-0} != 1 ]] || { echo 'error: mocked update failure'; exit 17; } ;;
  'build all') [[ ${MOCK_BUILD_FAIL:-0} != 1 ]] || { echo 'error: mocked aggregate failure'; exit 18; } ;;
  'build exe:compile-escrow-v2') [[ ${MOCK_TARGET_FAIL:-0} != 1 ]] || { echo 'error: mocked target failure'; exit 19; } ;;
  'list-bin '*) echo "$MOCK_BIN/mock-exporter" ;;
  'run exe:plutus-smoke') [[ ${MOCK_SMOKE_FAIL:-0} != 1 ]] || { echo 'error: mocked smoke failure'; exit 21; } ;;
  'test escrow-v2-tests') [[ ${MOCK_TEST_FAIL:-0} != 1 ]] || { echo 'error: mocked suite failure'; exit 20; } ;;
esac
MOCK
cat > "$TMP/bin/mock-exporter" <<'MOCK'
#!/usr/bin/env bash
[[ -d "$1" ]]
[[ ${MOCK_EXPORT_FAIL:-0} != 1 ]] || { echo 'error: mocked export failure'; exit 22; }
echo 'mock export (no real script)' 
MOCK
chmod +x "$TMP/bin/"*
cd "$P"
export COXY_JOBS=1
orig=$(sha256sum flake.lock)
run() { bash "$P/plutus" "$@" > "$TMP/output" 2>&1; }
expect_failure() { if run "$@"; then cat "$TMP/output"; echo "Expected failure: $*" >&2; exit 1; fi; }
latest() { printf '%s/logs/cli/%s' "$P" "$(cat "$P/logs/cli/latest")"; }
check() { if ! "$@"; then cat "$TMP/output"; echo "Assertion failed: $*" >&2; exit 1; fi; }
run all --jobs 2 || { cat "$TMP/output"; exit 1; }
check grep -Fxq 'Result: PASS' "$(latest)/result"
check grep -Fxq 'build all --enable-tests -j2' "$MOCK_CALLS"
check test "$(grep -c '^compile-\|^escrow\|^project-\|^milestone\|^dispute\|^vesting\|^parameterized-\|^voting\|^auction\|^amm\|^template\|^universal\|^lock-\|^datred\|^starter' "$(latest)/compile-summary.tsv")" -eq 16
check test "$(wc -l < "$(latest)/test-summary.tsv")" -eq 8
check test -d "$P/artifacts/$(basename "$(latest)")"
check test "$orig" = "$(sha256sum flake.lock)"
echo 'PASS: complete mocked workflow, 16 exports, 7 suites, immutable lock, isolated snapshot'
: > "$MOCK_CALLS"
run all --skip-update || { cat "$TMP/output"; exit 1; }
check grep -Fq $'update\tSKIP\t-' "$(latest)/stages.tsv"
if grep -Fxq update "$MOCK_CALLS"; then exit 1; fi
echo 'PASS: skip-update reuses indices'
run bootstrap || { cat "$TMP/output"; exit 1; }
check grep -Fq 'Reusing existing Nix installation' "$TMP/output"
run setup --skip-update || { cat "$TMP/output"; exit 1; }
check grep -Fxq 'Result: PASS' "$(latest)/result"
echo 'PASS: setup/bootstrap reuse existing mocked Nix without reinstalling'
: > "$MOCK_CALLS"
export MOCK_BUILD_FAIL=1 MOCK_TARGET_FAIL=1 MOCK_TEST_FAIL=1
expect_failure all
check grep -Fq 'Result: FAIL' "$(latest)/result"
check grep -Fq $'escrow-v2\tFAIL\tSKIP' "$(latest)/compile-summary.tsv"
check grep -Fq $'starter\tPASS\tPASS_DECODE_ONLY' "$(latest)/compile-summary.tsv"
check grep -Fq $'escrow-v2-tests\tFAIL' "$(latest)/test-summary.tsv"
check grep -Fq $'escrow-uplc-tests\tPASS' "$(latest)/test-summary.tsv"
check grep -Fq 'mocked aggregate failure' "$(latest)/diagnostics.txt"
unset MOCK_BUILD_FAIL MOCK_TARGET_FAIL MOCK_TEST_FAIL
echo 'PASS: aggregate/target/test failure continues later targets, reports nonzero'
: > "$MOCK_CALLS"
export MOCK_UPDATE_FAIL=1
expect_failure all
if grep -q '^build ' "$MOCK_CALLS"; then exit 1; fi
unset MOCK_UPDATE_FAIL
echo 'PASS: update failure stops pipeline'
export MOCK_EXPORT_FAIL=1
expect_failure export
check grep -Fq $'starter\tPASS\tFAIL' "$(latest)/compile-summary.tsv"
unset MOCK_EXPORT_FAIL
: > "$MOCK_CALLS"
export MOCK_SMOKE_FAIL=1
expect_failure export
check grep -Fq $'plutus-smoke\tFAIL\tSKIP' "$(latest)/compile-summary.tsv"
if grep -q '^build ' "$MOCK_CALLS"; then exit 1; fi
unset MOCK_SMOKE_FAIL
echo 'PASS: export failure continues; smoke failure stops exporters'
: > "$MOCK_CALLS"
export MOCK_GHC=9.6.6
expect_failure all
if grep -Fxq update "$MOCK_CALLS"; then exit 1; fi
unset MOCK_GHC
echo 'PASS: wrong GHC blocks update/build'
export MOCK_NIX_FAIL=1
expect_failure doctor
check grep -Fq 'mocked Nix failure' "$(latest)/diagnostics.txt"
unset MOCK_NIX_FAIL
echo 'PASS: Nix evaluation failure reported'
run status || { cat "$TMP/output"; exit 1; }
run diagnostics || { cat "$TMP/output"; exit 1; }
run cabal build exe:compile-escrow-v3 -j1 || { cat "$TMP/output"; exit 1; }
check grep -Fxq 'build exe:compile-escrow-v3 -j1' "$MOCK_CALLS"
expect_failure all --jobs 0
expect_failure build --skip-update
# Local overrides may alter the pins and are deliberately not read.
touch cabal.project.local
expect_failure build
rm cabal.project.local
# Hold the lock from a different process, ensure a competing build refuses.
( flock -x 8; touch "$TMP/held"; while [[ ! -e "$TMP/release" ]]; do sleep 0.05; done ) 8>logs/cli/.lock &
locker=$!
while [[ ! -e "$TMP/held" ]]; do sleep 0.05; done
if run build; then touch "$TMP/release"; wait "$locker"; exit 1; fi
touch "$TMP/release"; wait "$locker"
check test "$orig" = "$(sha256sum flake.lock)"
echo 'PASS: status, diagnostics, Cabal passthrough, invalid options, local override and concurrency guards'
echo 'ALL CLI MOCK TESTS PASSED (not real Plutus compilation)'
