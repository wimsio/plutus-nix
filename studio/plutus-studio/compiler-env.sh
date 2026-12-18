#!/usr/bin/env bash
# The only commands accepted by the Studio runner are fixed compiler operations.
set -euo pipefail
for tool in ghc cabal pkg-config; do
  command -v "$tool" >/dev/null || { echo "ERROR: $tool is unavailable in the selected compiler environment." >&2; exit 1; }
done
version=$(ghc --numeric-version)
printf 'GHC: %s\n' "$version"
[[ "$version" == 9.6.7 ]] || { echo "ERROR: expected GHC 9.6.7, not $version." >&2; exit 1; }
cabal --version
for lib in libsodium libsecp256k1 libblst; do
  pkg-config --exists "$lib" || { echo "ERROR: Missing $lib; use the pinned Nix environment." >&2; exit 1; }
  printf '%s: %s\n' "$lib" "$(pkg-config --modversion "$lib")"
done
printf 'PASS: pinned compiler and cryptographic dependencies\n'
if (($#)); then
  exec cabal "$@"
fi
