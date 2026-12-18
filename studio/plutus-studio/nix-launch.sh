#!/usr/bin/env bash
# Source only standard Nix installer environment scripts, if needed.
set -eo pipefail
if ! command -v nix >/dev/null 2>&1; then
  for profile in /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh "$HOME/.nix-profile/etc/profile.d/nix.sh" "$HOME/.local/state/nix/profiles/profile/etc/profile.d/nix.sh"; do
    if [[ -r "$profile" ]]; then
      # Official Nix profile scripts establish PATH and the store environment.
      source "$profile"
      command -v nix >/dev/null 2>&1 && break
    fi
  done
fi
command -v nix >/dev/null 2>&1 || { echo 'ERROR: Nix not found. Install Nix once, or start Studio in your working GHC 9.6.7 shell with --build-mode native.' >&2; exit 1; }
exec nix "$@"
