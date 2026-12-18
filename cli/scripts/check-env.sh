#!/usr/bin/env bash
set -euo pipefail
for command in ghc cabal pkg-config; do
  command -v "$command" >/dev/null || { echo "MISSING: $command; enter the GHC 9.6.7 Nix shell"; exit 1; }
done
version=$(ghc --numeric-version)
printf 'GHC: %s\n' "$version"
[[ "$version" == 9.6.7 ]] || { echo "ERROR: expected GHC 9.6.7, not $version"; exit 1; }
cabal --version
for lib in libsodium libsecp256k1 libblst; do
  pkg-config --exists "$lib" || { echo "MISSING: $lib"; exit 1; }
  printf '%s: %s\n' "$lib" "$(pkg-config --modversion "$lib")"
done
printf 'PASS: compiler and crypto libraries present\n'
