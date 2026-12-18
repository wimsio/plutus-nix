#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
source_lock=${1:-"$HOME/coxy-plutus-escrow-ghc967/flake.lock"}
[[ -f "$source_lock" ]] || { echo "Cannot find tested flake.lock. Enter the existing working escrow Nix shell instead."; exit 1; }
if [[ -e flake.lock ]]; then
  if cmp -s "$source_lock" flake.lock; then echo 'PASS: same lock already present'; exit 0; fi
  echo 'Refusing to overwrite a different flake.lock. Review it first.'; exit 1
fi
cp "$source_lock" flake.lock
printf 'PASS: copied your known working Nix lock. No dependency updates.\n'
